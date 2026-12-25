package org.podval.tools.publish.site

import org.podval.tools.publish.TempSite
import org.scalatest.BeforeAndAfterAll
import org.scalatest.funsuite.AnyFunSuite
import com.sun.net.httpserver.{HttpExchange, HttpServer}
import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets
import java.util.concurrent.{ConcurrentHashMap, ConcurrentLinkedQueue, ExecutorService, Executors}
import java.util.concurrent.atomic.AtomicInteger
import scala.jdk.CollectionConverters.*

final class ExternalLinksSpec extends AnyFunSuite with BeforeAndAfterAll:
  private val requests: ConcurrentLinkedQueue[(String, String)] = ConcurrentLinkedQueue()
  private var server: Option[HttpServer] = None

  private val requestCounts: ConcurrentHashMap[String, AtomicInteger] = ConcurrentHashMap()
  private val inFlight: AtomicInteger = AtomicInteger(0)
  private val peakInFlight: AtomicInteger = AtomicInteger(0)
  private var executor: Option[ExecutorService] = None

  // The nth request (from 1) for this path, across methods.
  private def nth(path: String): Int =
    requestCounts.computeIfAbsent(path, _ => AtomicInteger(0)).incrementAndGet()

  override def beforeAll(): Unit =
    super.beforeAll()
    // Wildcard bind: `127.0.0.1` and `127.0.0.2` are two hosts to the client and one server here.
    val created: HttpServer = HttpServer.create(InetSocketAddress(0), 0)
    val pool: ExecutorService = Executors.newCachedThreadPool()
    created.setExecutor(pool)
    executor = Some(pool)
    created.createContext("/", (exchange: HttpExchange) =>
      val method: String = exchange.getRequestMethod
      val path: String = Option(exchange.getRequestURI.getPath).getOrElse("/")
      requests.add((method, path))
      if path.startsWith("/slow") then
        val now: Int = inFlight.incrementAndGet()
        peakInFlight.accumulateAndGet(now, (a, b) => math.max(a, b))
        Thread.sleep(300)
        inFlight.decrementAndGet()
      val code: Int =
        if path == "/head-405" && method.equalsIgnoreCase("HEAD") then 405
        else if path == "/missing" || path == "/missing-note" || path.startsWith("/slow-gone") then 404
        else if path == "/ünïcode-missing" || path == "/a b-missing" || path == "/a|b-missing" then 404
        else if path == "/flaky" then (if nth(path) == 1 then 503 else 200)
        else if path == "/rate-limited" then
          if nth(path) == 1 then
            exchange.getResponseHeaders.set("Retry-After", "0")
            429
          else 200
        else if path == "/always-503" then 503
        else 200
      if method.equalsIgnoreCase("HEAD") then
        exchange.sendResponseHeaders(code, -1)
        exchange.close()
      else
        val body: Array[Byte] = "ok".getBytes(StandardCharsets.UTF_8)
        exchange.sendResponseHeaders(code, body.length.toLong)
        val out = exchange.getResponseBody
        out.write(body)
        out.close()
    )
    created.start()
    server = Some(created)

  override def afterAll(): Unit =
    server.foreach(_.stop(0))
    executor.foreach(_.shutdownNow())
    super.afterAll()

  private def port: Int = server.get.getAddress.getPort

  private def base: String = s"http://127.0.0.1:$port"

  private def hits(path: String): Seq[String] =
    requests.asScala.toSeq.collect:
      case (method, hit) if hit == path => method

  private def config(check: Boolean): String =
    val flag: String = if check then "check-links: true\n" else ""
    s"""title: External Links
       |description: checker
       |domain: links.test
       |author: Test
       |email: test@links.test
       |$flag""".stripMargin

  private def generate(files: Map[String, String]): String =
    requests.clear()
    requestCounts.clear()
    inFlight.set(0)
    peakInFlight.set(0)
    var errors: String = ""
    TempSite.withSite(files): (_, target) =>
      errors = TempSite.htmlRaw(target, "errors.html")
    errors

  private def countBroken(errors: String): Int =
    "broken external link:".r.findAllIn(errors).size

  test("a broken external link fails the build when errors are not warnings") {
    requests.clear()
    val thrown: IllegalStateException = intercept[IllegalStateException]:
      TempSite.withSite(
        Map(
          "_site_config.yml" -> config(check = true),
          "index.md" -> s"[dead]($base/missing)\n"
        ),
        treatErrorsAsWarnings = false
      )((_, _) => ())
    assert(thrown.getMessage == "There were errors")
  }

  test("check-links off does not request a broken url") {
    val errors: String = generate(Map(
      "_site_config.yml" -> config(check = false),
      "index.md" -> s"[dead]($base/missing)\n"
    ))
    assert(!errors.contains("broken external"), errors)
    assert(requests.isEmpty, requests.toString)
  }

  test("a live anchor and image are requested once and not reported") {
    val errors: String = generate(Map(
      "_site_config.yml" -> config(check = true),
      "index.md" ->
        s"""[ok]($base/ok)
           |
           |![pic]($base/ok)
           |""".stripMargin
    ))
    assert(!errors.contains("broken external"), errors)
    assert(hits("/ok") == Seq("HEAD"), requests.toString)
  }

  test("duplicate urls are fetched once and reported once per page") {
    val missing: String = s"$base/missing"
    val note: String = s"$base/missing-note"
    val errors: String = generate(Map(
      "_site_config.yml" -> config(check = true),
      "index.md" -> "Home.\n",
      "_posts/2020-01-02-dead.md" ->
        s"""[a]($missing) and [b]($missing#frag).[^n]
           |
           |[^n]: [c]($note)
           |""".stripMargin,
      "other.md" -> s"[d]($missing)\n"
    ))
    assert(countBroken(errors) == 3, errors)
    assert(errors.contains("/_posts/2020-01-02-dead.md"), errors)
    assert(errors.contains("/other.md"), errors)
    assert(errors.contains(note), errors)
    assert(hits("/missing") == Seq("HEAD"), requests.toString)
    assert(hits("/missing-note") == Seq("HEAD"), requests.toString)
  }

  test("mailto and a same-host url are not requested") {
    val errors: String = generate(Map(
      "_site_config.yml" -> config(check = true),
      "index.md" ->
        """[mail](mailto:a@b.test)
          |[self](http://links.test/nope)
          |""".stripMargin
    ))
    assert(requests.isEmpty, requests.toString)
    assert(errors.contains("spurious external"), errors)
    assert(errors.contains("http://links.test/nope"), errors)
    assert(!errors.contains("broken external"), errors)
    assert(!errors.contains("mailto:a@b.test"), errors)
  }

  test("https on the same host is a self-link and is not requested") {
    val errors: String = generate(Map(
      "_site_config.yml" -> config(check = true),
      "index.md" -> "[self](https://links.test/nope)\n"
    ))
    assert(requests.isEmpty, requests.toString)
    assert(errors.contains("spurious external"), errors)
    assert(errors.contains("https://links.test/nope"), errors)
    assert(!errors.contains("broken external"), errors)
  }

  test("www is not a self-link and is not fetched when check-links is off") {
    val errors: String = generate(Map(
      "_site_config.yml" -> config(check = false),
      "index.md" -> "[other](https://www.links.test/nope)\n"
    ))
    assert(requests.isEmpty, requests.toString)
    assert(!errors.contains("spurious external"), errors)
    assert(!errors.contains("broken external"), errors)
  }

  test("HEAD 405 is retried with GET") {
    val errors: String = generate(Map(
      "_site_config.yml" -> config(check = true),
      "index.md" -> s"[x]($base/head-405)\n"
    ))
    assert(!errors.contains("broken external"), errors)
    assert(hits("/head-405") == Seq("HEAD", "GET"), requests.toString)
  }

  test("a url inside a fenced code block is not requested") {
    val errors: String = generate(Map(
      "_site_config.yml" -> config(check = true),
      "index.md" ->
        s"""```
           |$base/missing
           |```
           |""".stripMargin
    ))
    assert(!errors.contains("broken external"), errors)
    assert(requests.isEmpty, requests.toString)
  }

  test("a transcluded url is reported on the source page") {
    val errors: String = generate(Map(
      "_site_config.yml" -> config(check = true),
      "index.md" -> "Home.\n",
      "target.md" ->
        s"""---
           |title: Target
           |---
           |[dead]($base/missing)
           |""".stripMargin,
      "host.md" ->
        """---
          |title: Host
          |---
          |![[target]]
          |""".stripMargin
    ))
    assert(countBroken(errors) == 1, errors)
    assert(errors.contains("/target.md"), errors)
    assert(!errors.contains("/host.md"), errors)
    assert(hits("/missing") == Seq("HEAD"), requests.toString)
  }

  test("a non-ASCII path and query are requested and a missing one is reported") {
    val errors: String = generate(Map(
      "_site_config.yml" -> config(check = true),
      "index.md" -> s"[dead]($base/ünïcode-missing?q=ö)\n"
    ))
    assert(countBroken(errors) == 1, errors)
    assert(hits("/ünïcode-missing") == Seq("HEAD"), requests.toString)
  }

  test("a space or a pipe in the path is encoded and requested") {
    val errors: String = generate(Map(
      "_site_config.yml" -> config(check = true),
      "index.md" ->
        s"""<a href="$base/a b-missing">a</a>
           |
           |[b]($base/a|b-missing)
           |""".stripMargin
    ))
    assert(countBroken(errors) == 2, errors)
    assert(hits("/a b-missing") == Seq("HEAD"), requests.toString)
    assert(hits("/a|b-missing") == Seq("HEAD"), requests.toString)
    assert(!errors.contains("unresolved"), errors)
  }

  test("a url that cannot be parsed is reported, not requested and not left to site resolution") {
    val errors: String = generate(Map(
      "_site_config.yml" -> config(check = true),
      "index.md" ->
        """<a href="http://exa mple.org/x">space</a>
          |
          |[underscore](http://my_host.test/x)
          |""".stripMargin
    ))
    assert(requests.isEmpty, requests.toString)
    assert(countBroken(errors) == 2, errors)
    assert(errors.contains("unparsable URL"), errors)
    assert(!errors.contains("unresolved"), errors)
  }

  test("a 503 then a 200 is live") {
    val errors: String = generate(Map(
      "_site_config.yml" -> config(check = true),
      "index.md" -> s"[x]($base/flaky)\n"
    ))
    assert(!errors.contains("external link"), errors)
    assert(hits("/flaky") == Seq("HEAD", "HEAD"), requests.toString)
  }

  test("a 429 with Retry-After then a 200 is live") {
    val errors: String = generate(Map(
      "_site_config.yml" -> config(check = true),
      "index.md" -> s"[x]($base/rate-limited)\n"
    ))
    assert(!errors.contains("external link"), errors)
    assert(hits("/rate-limited") == Seq("HEAD", "HEAD"), requests.toString)
  }

  test("a 503 that persists is inconclusive and does not fail the build") {
    requests.clear()
    var errors: String = ""
    TempSite.withSite(
      Map(
        "_site_config.yml" -> config(check = true),
        "index.md" -> s"[x]($base/always-503)\n"
      ),
      treatErrorsAsWarnings = false
    ): (_, target) =>
      errors = TempSite.htmlRaw(target, "errors.html")
    assert(errors.contains("inconclusive external link"), errors)
    assert(errors.contains("503 after 3 attempts"), errors)
    assert(!errors.contains("broken external"), errors)
    assert(hits("/always-503") == Seq("HEAD", "HEAD", "HEAD"), requests.toString)
  }

  test("a 404 is not retried") {
    generate(Map(
      "_site_config.yml" -> config(check = true),
      "index.md" -> s"[x]($base/missing)\n"
    ))
    assert(hits("/missing") == Seq("HEAD"), requests.toString)
  }

  test("one host sees at most two requests at a time, and errors keep the order of the links") {
    val links: Seq[String] = (1 to 6).map(n => s"$base/slow-gone/$n")
    val errors: String = generate(Map(
      "_site_config.yml" -> config(check = true),
      "index.md" -> links.map(link => s"[l]($link)\n").mkString("\n")
    ))
    assert(countBroken(errors) == 6, errors)
    assert(peakInFlight.get == 2, peakInFlight.toString)
    val positions: Seq[Int] = links.map(errors.indexOf)
    assert(positions.forall(_ >= 0), errors)
    assert(positions == positions.sorted, errors)
  }

  test("different hosts are requested at the same time") {
    val other: String = s"http://127.0.0.2:$port"
    val links: Seq[String] =
      (1 to 3).map(n => s"$base/slow-gone/$n") ++ (1 to 3).map(n => s"$other/slow-gone/$n")
    val errors: String = generate(Map(
      "_site_config.yml" -> config(check = true),
      "index.md" -> links.map(link => s"[l]($link)\n").mkString("\n")
    ))
    assert(countBroken(errors) == 6, errors)
    assert(peakInFlight.get == 4, peakInFlight.toString)
  }
