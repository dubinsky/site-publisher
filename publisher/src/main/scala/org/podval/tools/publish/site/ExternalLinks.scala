package org.podval.tools.publish.site

import org.podval.tools.publish.markup.{AssetRef, PageErrorKind, Transclusion}
import org.podval.tools.publish.page.PageSource
import org.podval.xml.{Xml, XmlAttribute, XmlElement}
import scala.annotation.tailrec
import scala.collection.mutable
import scala.jdk.OptionConverters.*
import scala.util.control.NonFatal
import java.net.{URI, UnknownHostException}
import java.nio.channels.UnresolvedAddressException
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.time.Duration
import java.util.Locale
import java.util.concurrent.{Callable, ConcurrentHashMap, Executors, Semaphore, ThreadFactory}

/** Author-written `http`/`https` URLs, fetched once per generate when `check-links` is on.
  * `check` only collects. `flush` requests every distinct URL, several at a time, and then reports in the order the
  * pages named them. Page rendering and the error log stay on one thread.
  */
final class ExternalLinks(site: Site):
  private final case class Pending(source: PageSource, href: String, uri: URI):
    def key: String = uri.toString

  private val fetched: mutable.Map[String, ExternalLinks.Outcome] = mutable.Map.empty
  private val seen: mutable.Set[(String, String)] = mutable.Set.empty
  private val pending: mutable.ListBuffer[Pending] = mutable.ListBuffer.empty
  private val hostPermits: ConcurrentHashMap[String, Semaphore] = ConcurrentHashMap()

  private lazy val http: HttpClient = HttpClient.newBuilder()
    .followRedirects(HttpClient.Redirect.NORMAL)
    .connectTimeout(ExternalLinks.connectTimeout)
    .build()

  def check(xml: Xml.Element, source: PageSource): Unit =
    if site.config.checkLinks then
      site.logExternalLinkCheck()
      walk(xml, source)

  /** Requests what `check` collected and reports the results. Called once pages are written, before `/errors.html`. */
  def flush(): Unit =
    val batch: List[Pending] = pending.toList
    pending.clear()
    val uris: List[URI] = batch.map(_.uri).distinctBy(_.toString).filterNot(uri => fetched.contains(uri.toString))
    if uris.nonEmpty then
      site.log.info(s"Requesting ${uris.length} external links")
      request(uris).foreach((key, outcome) => fetched.put(key, outcome))
    batch.foreach: link =>
      fetched(link.key) match
        case ExternalLinks.Outcome.Live => ()
        case ExternalLinks.Outcome.Broken(detail, cause) =>
          link.source.error(PageErrorKind.BrokenLink, s"'${link.href}' ($detail)", cause)
        case ExternalLinks.Outcome.Inconclusive(detail, cause, _) =>
          site.error(
            link.source.sourcePath,
            PageErrorKind.InconclusiveLink,
            s"'${link.href}' ($detail)",
            cause,
            failsBuild = false
          )

  private def walk(element: Xml.Element, source: PageSource): Unit =
    if !Transclusion.isChrome(element) && !element.isElement(XmlElement.Code) then
      urlOf(element).foreach(consider(_, source))
      element.childElements.foreach(walk(_, source))

  private def urlOf(element: Xml.Element): Option[String] =
    if element.isA then element.getNonEmpty(XmlAttribute.Href)
    else AssetRef.resourceAttr(element).flatMap(element.getNonEmpty)

  private def consider(href: String, source: PageSource): Unit =
    ExternalUrl.normalize(href).foreach:
      case Left(reason) =>
        if seen.add((source.sourcePath.toString, href)) then
          source.error(PageErrorKind.BrokenLink, s"'$href' (unparsable URL: $reason)")
      case Right(uri) =>
        if !site.sameSiteHost(uri) && seen.add((source.sourcePath.toString, uri.toString)) then
          pending += Pending(source, href, uri)

  private def request(uris: List[URI]): List[(String, ExternalLinks.Outcome)] =
    val pool = Executors.newFixedThreadPool(
      math.min(ExternalLinks.concurrency, uris.length),
      new ThreadFactory:
        override def newThread(task: Runnable): Thread =
          val thread: Thread = Thread(task, "external-links")
          thread.setDaemon(true)
          thread
    )
    try
      uris
        .map(uri => pool.submit[(String, ExternalLinks.Outcome)](new Callable[(String, ExternalLinks.Outcome)]:
          override def call(): (String, ExternalLinks.Outcome) = (uri.toString, check(uri))
        ))
        .map(_.get())
    finally pool.shutdown()

  private def check(uri: URI): ExternalLinks.Outcome =
    site.log.debug(s"Checking $uri")
    @tailrec def attempt(number: Int): ExternalLinks.Outcome =
      val result: ExternalLinks.Outcome = withHostPermit(uri)(probe(uri))
      result match
        case ExternalLinks.Outcome.Inconclusive(detail, _, retryAfter) if number < ExternalLinks.attempts =>
          site.log.debug(s"Retrying $uri after $detail")
          Thread.sleep(ExternalLinks.backoff(number, retryAfter).toMillis)
          attempt(number + 1)
        case ExternalLinks.Outcome.Inconclusive(detail, cause, _) =>
          val exhausted: String = s"$detail after ${ExternalLinks.attempts} attempts"
          if cause.exists(ExternalLinks.unresolvedHost) then ExternalLinks.Outcome.Broken(exhausted, cause)
          else ExternalLinks.Outcome.Inconclusive(exhausted, cause, None)
        case other => other
    attempt(1)

  private def withHostPermit[T](uri: URI)(body: => T): T =
    val permits: Semaphore = hostPermits.computeIfAbsent(uri.getHost, _ => Semaphore(ExternalLinks.concurrencyPerHost))
    permits.acquire()
    try body
    finally permits.release()

  private def probe(uri: URI): ExternalLinks.Outcome =
    try
      val head: HttpResponse[Void] = send(uri, head = true)
      val response: HttpResponse[Void] =
        if ExternalLinks.retryWithGet(head.statusCode) then send(uri, head = false) else head
      ExternalLinks.outcome(response.statusCode, response.headers.firstValue("Retry-After").toScala)
    catch
      case NonFatal(e) => ExternalLinks.outcome(e)

  private def send(uri: URI, head: Boolean): HttpResponse[Void] =
    val builder: HttpRequest.Builder = HttpRequest.newBuilder(uri)
      .timeout(ExternalLinks.requestTimeout)
      .header("User-Agent", ExternalLinks.userAgent)
      .header("Accept", "*/*")
    val request: HttpRequest = if head then builder.HEAD().build() else builder.GET().build()
    http.send(request, HttpResponse.BodyHandlers.discarding())

object ExternalLinks:
  enum Outcome derives CanEqual:
    case Live
    case Broken(detail: String, cause: Option[Throwable])
    /** Not settled by the last attempt. `retryAfter` is the host's `Retry-After`, when it sent one. */
    case Inconclusive(detail: String, cause: Option[Throwable], retryAfter: Option[String])

  // A reader opening the link in a browser. Java's default agent is blocked by hosts that still serve browsers.
  private val userAgent: String =
    "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) " +
      "Chrome/131.0.0.0 Safari/537.36"

  private val connectTimeout: Duration = Duration.ofSeconds(5)
  private val requestTimeout: Duration = Duration.ofSeconds(10)

  // Requests in flight overall, and against one host: a host that rate-limits answers 429 to a burst.
  private val concurrency: Int = 8
  private val concurrencyPerHost: Int = 2

  private[site] val attempts: Int = 3
  private val maxRetryAfter: Duration = Duration.ofSeconds(30)

  // Some hosts reject HEAD and still serve GET.
  private def retryWithGet(status: Int): Boolean = status == 403 || status == 405 || status == 501

  private[site] def outcome(status: Int, retryAfter: Option[String]): Outcome =
    if status < 400 then Outcome.Live
    else if status == 408 || status == 429 || status >= 500 then Outcome.Inconclusive(status.toString, None, retryAfter)
    else Outcome.Broken(status.toString, None)

  private[site] def outcome(failure: Throwable): Outcome =
    val detail: String = Option(failure.getMessage).filter(_.nonEmpty).getOrElse(failure.getClass.getSimpleName)
    Outcome.Inconclusive(detail, Some(failure), None)

  // A host name that still does not resolve after the retries is a dead link.
  // Every other transport failure says nothing certain about the link.
  private[site] def unresolvedHost(failure: Throwable): Boolean =
    Iterator.iterate(failure)(_.getCause).takeWhile(_ != null).exists:
      case _: UnknownHostException | _: UnresolvedAddressException => true
      case _ => false

  private[site] def backoff(attempt: Int, retryAfter: Option[String]): Duration =
    retryAfter.flatMap(_.trim.toLongOption).filter(_ >= 0).fold(Duration.ofSeconds(1L << (attempt - 1))): seconds =>
      val requested: Duration = Duration.ofSeconds(seconds)
      if requested.compareTo(maxRetryAfter) > 0 then maxRetryAfter else requested
