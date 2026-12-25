package org.podval.tools.publish.site

import org.podval.metadata.{Language, Term, TermCatalog}
import org.podval.tools.publish.js.{GoogleFonts, HeadContribution}
import org.podval.tools.publish.markup.{Apparatus, AsciiDocMarkup, Link, PageErrorKind, PageErrorReporter,
  TeiCalendar, Terms}
import org.podval.tools.publish.path.{Href, LinkTarget, Path, UrlPath}
import org.podval.tools.publish.prose.ProseOptions
import org.podval.tools.publish.layout.SiteLayout
import org.podval.tools.publish.page.{AuthoredHarvest, EmbeddedAsset, Errors, MarkupPage, Page, PageContent, PdfPage,
  Posts, QueryBlock, SiteChrome, Tags}
import org.podval.tools.publish.util.{Files, Git, Http, Ignore, Logging, ObsidianConfig, PackageVersion}
import org.podval.xml.{Xml, XmlParser}
import org.podval.xml.dsl.{*, given}
import com.sun.net.httpserver.HttpServer
import com.microsoft.playwright.{Browser, Playwright}
import org.slf4j.{Logger, LoggerFactory}
import java.io.File
import java.net.{URI, URISyntaxException}
import java.time.{Instant, OffsetDateTime, ZoneId}

final class Site(options: SiteOptions) extends HeadContribution:
  private val themeStylesheetPath: Path =
    Path("assets", "css", "theme").withExtension("css")

  override def styleLinks: List[Xml.Element] =
    val main: Xml.Element =
      link(rel := "stylesheet", href := UrlPath.encodePath(EmbeddedAsset.mainStyleSheet))
    val theme: List[Xml.Element] =
      if pages.contains(themeStylesheetPath) then
        List(link(rel := "stylesheet", href := UrlPath.encodePath(themeStylesheetPath.toString)))
      else
        Nil
    GoogleFonts.links ++ (main :: theme)

  // In <head> so it runs even when later markup is ill-formed and swallows body scripts.
  override def headScripts: List[Xml.Element] =
    List(script().inlineJs(Site.siteSettingsJs))
  
  // Directories
  val proseOptions: ProseOptions = ProseOptions(options.width, options.sentencePerLine)

  val sourceDirectory: File = File(options.sourceDirectoryPath).getAbsoluteFile
  Files.requireExists(sourceDirectory)
  Files.requireDirectory(sourceDirectory)

  def sourceFile(sourcePath: Path): File = sourcePath.file(sourceDirectory)

  val targetDirectory: File = SiteLayout.resolveTarget(sourceDirectory, options.targetDirectoryName)
  // Write root: staging during generate, the public target after a successful swap.
  private var outputDirectoryVar: File = targetDirectory
  // Before config decode: a bad `_site_config.yml` throws from this constructor, and a crash
  // between the two renames must still put the last good tree back.
  recoverInterruptedSwap()
  if targetDirectory.exists() then Files.requireDirectory(targetDirectory)

  val draftsDirectoryName: Option[String] = options.draftsDirectoryName

  // Configuration
  private val configFile: File = File(sourceDirectory, "_site_config.yml")
  Files.requireExists(configFile)
  Files.requireFile(configFile)

  val config: Config = Config.decode(Files.read(configFile)) match
    case Left(message) =>
      throw IllegalArgumentException(
        s"Malformed Config (org.podval.tools.publisher ${Site.publisherVersion}): $message"
      )
    case Right(result) => result

  private[publish] val credit: SiteCredit = SiteCredit.from(config)

  /** IANA zone from `timezone`, or the JVM default when `timezone` is omitted.
    * A present value that is not a `ZoneId` has already failed in `Config.decode`. */
  val zone: ZoneId = config.timezone.getOrElse(ZoneId.systemDefault)

  def toOffsetDateTime(instant: Instant): OffsetDateTime = instant.atZone(zone).toOffsetDateTime

  /** Local calendar date of an instant in the site zone. TEI `date/@when` and mentions `date`. */
  private[publish] def publishedWhen(time: Instant): String =
    toOffsetDateTime(time).toLocalDate.toString

  val language: SiteLanguage = SiteLanguage(config.lang)

  val languageSpec: Language.Spec = language.interface.toSpec

  val teiDefaultCalendarIsJulian: Boolean = config.teiDefaultCalendar.contains(TeiCalendar.Julian)

  val domain: Hostname = config.domain

  def https(path: String): String = Site.https(domain, path)

  def publicHref(
    path: Path,
    fragment: Option[String] = None,
    query: Option[String] = None
  ): String =
    UrlPath.encodeUrl(
      CollectionAliases.canonicalPath(path, pages.collectionAliasEntries).written,
      fragment,
      query
    )

  // `mailto:` has a null host, so it is not a self-link; the comparison is the href host against `domain`.
  def sameSiteHost(host: String): Boolean =
    host.equalsIgnoreCase(domain.written)

  def sameSiteHost(uri: URI): Boolean =
    Option(uri.getHost).exists(sameSiteHost)

  def classifyLink(raw: String, errorReporter: PageErrorReporter): LinkTarget =
    try
      val uri: URI = URI(raw)
      Option(uri.getHost) match
        case Some(host) if sameSiteHost(host) =>
          errorReporter.error(PageErrorKind.SelfLink, raw)
          LinkTarget.SameHost(raw)
        case None if uri.getScheme == null =>
          LinkTarget.Site(Href.parse(raw))
        case _ =>
          LinkTarget.OffSite(raw)
    catch case _: URISyntaxException =>
      // An `http`/`https` URL is never a site path; the external-link check reports it when it cannot be requested.
      if ExternalUrl.isHttp(raw) then LinkTarget.OffSite(raw)
      else LinkTarget.Unparsed(Href.parse(raw))

  // Terms before pages: store axes and catalog titles resolve while pages load.
  val terms: TermCatalog = Site.loadTerms(sourceDirectory)

  // Components
  val pages: Pages = Pages(this)
  val dailyNotesDirectory: Option[Seq[String]] =
    Site.requireDailyNotes(sourceDirectory)
  val ignore: Ignore = Ignore.load(
    sourceDirectory,
    options.draftsDirectoryName.isDefined,
    dailyNotesDirectory
  )
  val git: Git = Git(sourceDirectory)
  val backLinks: BackLinks = BackLinks()
  val transclusions: TransclusionEdges = TransclusionEdges()
  val queryBlock: QueryBlock = QueryBlock(this)
  val categories: Categories = Categories()
  val tags: Tags = Tags(this)
  val posts: Posts = Posts(this)
  val externalLinks: ExternalLinks = ExternalLinks(this)
  private var loggedExternalLinkCheck: Boolean = false
  private[site] def logExternalLinkCheck(): Unit =
    if !loggedExternalLinkCheck then
      loggedExternalLinkCheck = true
      log.info("Checking external links")

  // Errors
  val errorLog: PageErrorLog = PageErrorLog(this, options.treatErrorsAsWarnings)
  val errors: Errors = Errors(this)

  // One pass at the end of load. siteHeader and the html attribute both read it.
  private var readerFeaturesVar: ReaderFeatures = ReaderFeatures.empty
  private[publish] def readerFeatures: ReaderFeatures = readerFeaturesVar

  def error(
    sourcePath: Path,
    kind: PageErrorKind,
    message: String,
    cause: Option[Throwable] = None,
    failsBuild: Boolean = true
  ): Unit =
    val causeMessage: Option[String] =
      cause.map(error => String.valueOf(error.getMessage))
    errorLog.error(PageError(sourcePath, kind, message, causeMessage, failsBuild))

  // Logging
  Logging.configureLogBack(options.logLevel)
  val log: Logger = LoggerFactory.getLogger(this.getClass)

  log.info(s"source directory: $sourceDirectory")
  log.info(s"target directory: $targetDirectory")
  log.info(s"configuration file: $configFile")
  log.debug(s"configuration:\n" + Config.encodeToString(config))
  log.debug(s"ignore rules:\n" + ignore.rules)

  // Google Analytics
  val googleAnalytics: Option[GoogleAnalyticsId] = if !options.production then None else config.googleAnalytics

  lazy val license: Option[Xml.Element] = credit.licenseName.map: name =>
    link(
      rel := "license",
      titleAttr := name,
      credit.licenseLink.map(url => href := url.written)
    )

  lazy val favicon: Option[Xml.Element] =
    config.favicon.map: icon =>
      link(rel := "icon", href := UrlPath.encodePath(icon.href.toString), `type` := icon.mediaType)

  def prettyPrint(): Unit = PrettyPrint.run(options)

  def generate(): Unit =
    try
      loadAndGenerate()
    finally
      stopHttpServer()

  def serve(): Unit =
    loadAndGenerate()
    log.info(s"Serving $targetDirectory on port $httpServerPort")

  // A failed page.write() used to follow Files.deleteDirectory of the target, so the previous
  // tree was already gone. Write beside it and rename only after every page, including PDFs.
  private def loadAndGenerate(): Unit =
    var swapped: Boolean = false
    var failed: Option[Throwable] = None
    try
      recoverInterruptedSwap()
      load()

      val staging: File = sidecar(SiteLayout.stagingDirectoryName(targetDirectory.getName))
      if staging.exists() then Files.deleteDirectory(staging)
      staging.mkdirs()
      require(staging.isDirectory, s"Cannot create staging directory: $staging")
      outputDirectoryVar = staging

      // PDFs print via HTTP from already-written HTML/assets; write them after
      // other HTML so any assets used are already written.
      // Errors is written last so diagnostics from rendering and PDF printing
      // appear on the Errors page.
      val (pdfPages, otherPages) = pages.pages.partition:
        case _: PdfPage => true
        case _ => false
      val (errorPages, rest) = otherPages.partition:
        case _: Errors => true
        case _ => false
      def write(page: Page): Unit =
        log.debug(s"Writing ${page.path}")
        page.write()
      (rest ++ pdfPages).foreach(write)
      externalLinks.flush()
      errorPages.foreach(write)

      CollectionAliases.write(outputDirectory, pages)
      errorLog.throwIfErrors()
      // Drop the PDF server before either rename. Its handler still names the staging path.
      stopHttpServer()
      Files.replaceDirectory(
        staging,
        targetDirectory,
        sidecar(SiteLayout.previousDirectoryName(targetDirectory.getName))
      )
      outputDirectoryVar = targetDirectory
      swapped = true
      log.info(s"Replaced $targetDirectory")
      log.info("Done generating!")
    catch
      case cause: Throwable =>
        failed = Some(cause)
        throw cause
    finally
      // Browser close can throw. Still drop a server rooted at the partial staging tree.
      var closeFailure: Option[Throwable] = None
      try
        stopConverters()
        git.close()
      catch case extra: Throwable => closeFailure = Some(extra)

      var cleanupFailure: Option[Throwable] = None
      if !swapped then
        try
          stopHttpServer()
          val parent: File = targetDirectory.getParentFile
          if parent != null then
            val staging: File = File(parent, SiteLayout.stagingDirectoryName(targetDirectory.getName))
            if staging.exists() then Files.deleteDirectory(staging)
          outputDirectoryVar = targetDirectory
        catch case extra: Throwable => cleanupFailure = Some(extra)

      val extras: Seq[Throwable] = closeFailure.toSeq ++ cleanupFailure.toSeq
      failed match
        case Some(cause) => extras.foreach(cause.addSuppressed)
        case None =>
          extras match
            case head +: tail =>
              tail.foreach(head.addSuppressed)
              throw head
            case Seq() => ()

  private def recoverInterruptedSwap(): Unit =
    Files.recoverInterruptedSwap(
      targetDirectory,
      sidecar(SiteLayout.previousDirectoryName(targetDirectory.getName)),
      sidecar(SiteLayout.stagingDirectoryName(targetDirectory.getName))
    )

  private def sidecar(directoryName: String): File =
    val parent: File = targetDirectory.getParentFile
    if parent == null then
      throw IllegalArgumentException(s"Target directory has no parent: $targetDirectory")
    File(parent, directoryName)

  private def load(): Unit =
    // Load all pages
    pages.load()

    // After load, before backlinks. The soft reference can still miss during the scan.
    pages.pages.foreach: page =>
      page.source.foreach(_.pin())
      page match
        case markup: MarkupPage =>
          markup.inlineListProse.foreach(_.pin())
          markup.storeProse.foreach(_.pin())
        case _ =>

    // After throwIfErrors: a missing category hub is an unresolved link, not a failed build.
    categories.resolve(this)

    // Gather back-links from authored trees. Store / entity-lists `xml` is an empty
    // root, so generated index → entity hrefs are not backlinks.
    // Absorbed authored prose, inlineListProse, and storeProse are harvested; the empty store /
    // entity-lists root is why generated index hrefs are not.
    val harvested: Seq[(MarkupPage, PageContent)] =
      pages.pages.flatMap:
        case markup: MarkupPage =>
          AuthoredHarvest.linkContents(markup).map(content => (markup, content))
        case _ => Nil
    harvested.foreach: (markup, content) =>
      // Ids inside teiHeader are absent from the published page: the document-header
      // table is built again from the raw header and does not keep them.
      val headerIds: Set[String] = content.xml
        .gather(element => Option.when(element.isNamed("teiHeader"))(element))
        .flatMap(_.gather(_.getId))
        .toSet
      backLinks.addBackLinks(
        content.xml.gatherWithParent(
          gatherElement = (element: Xml.Element, parent: Option[Xml.Element]) =>
            if !Link.isInternal(element) then None else BackLink(
              element,
              parent = parent.get,
              from = markup,
              ids = content.ids,
              inTeiHeader = element.getId.exists(headerIds.contains),
              containing = content.source.sourcePath
            )
        )
      )
    harvested.foreach: (markup, content) =>
      transclusions.add(transclusions.harvest(markup, content))

    val detected: ReaderFeatures = ReaderFeatures.detect(this)
    readerFeaturesVar = detected
    log.debug(
      s"reader features: glossary=${detected.glossary} citation=${detected.citation} " +
      s"choice=${detected.choice} transclusion=${detected.transclusion} facsimile=${detected.facsimile} " +
      s"add=${detected.apparatus.contains(Apparatus.Add)} " +
      s"del=${detected.apparatus.contains(Apparatus.Del)} " +
      s"see=${detected.apparatus.contains(Apparatus.See)} " +
      s"kinds=${detected.apparatus.map(_.token).mkString(" ")}"
    )

    queryBlock.harvest()

  private var playwrightVar: Option[Playwright] = None
  def playwright: Playwright = synchronized:
    playwrightVar.getOrElse:
      val result: Playwright = PdfPage.playwright
      playwrightVar = Some(result)
      result

  private var browserVar: Option[Browser] = None
  def browser: Browser = synchronized:
    browserVar.getOrElse:
      val result: Browser = PdfPage.browser(playwright)
      browserVar = Some(result)
      result

  private def stopConverters(): Unit =
    AsciiDocMarkup.closeAsciidoctor()
    browserVar.foreach(_.close())
    playwrightVar.foreach(_.close())

  private[publish] def outputDirectory: File = outputDirectoryVar

  private var httpServerVar: Option[HttpServer] = None

  private def httpServer: HttpServer = synchronized:
    httpServerVar.getOrElse:
      // Read at start. Do not close over the target from construction: PDFs print from staging.
      val root: File = outputDirectory
      val result: HttpServer = Http.start(
        root,
        raw => pages.redirectRequest(raw)
      )
      val port: Int = result.getAddress.getPort
      if port != Http.defaultPort then
        log.info(s"Port ${Http.defaultPort} in use; HTTP server on $port")
      httpServerVar = Some(result)
      result

  def httpServerPort: Int = httpServer.getAddress.getPort

  // stop(0) alone leaves the stopped server cached, still rooted at staging.
  private[site] def stopHttpServer(): Unit = synchronized:
    httpServerVar.foreach(_.stop(0))
    httpServerVar = None

  private[site] def isServing: Boolean = httpServerVar.nonEmpty

  def siteHeader(page: MarkupPage): Xml.Element = SiteChrome.header(this, page)

object Site:
  def https(domain: Hostname, path: String): String =
    require(path.startsWith("/"), path)
    s"https://${domain.written}$path"

  def publisherVersion: String = PackageVersion.of(classOf[Site])

  def requireDailyNotes(directory: File): Option[Seq[String]] =
    ObsidianConfig.requireDailyNotes(directory, publisherVersion)

  /** Built-in catalog, plus `{source}/_terms.xml` when that file exists. A bad file throws. */
  private[site] def loadTerms(directory: File): TermCatalog =
    val file: File = File(directory, "_terms.xml")
    if !file.isFile then Terms.catalog
    else
      val root: Xml.Element = XmlParser.parseXmlOrThrow(Files.read(file))
      val extra: Seq[Term] = Term.codec.decodeCatalogOrThrow(root, "Terms")
      Terms.catalog.merge(extra)

  private lazy val siteSettingsJs: String =
    Files.readResource("/org/podval/tools/publish/page/print-details.js") + "\n" +
      Files.readResource("/org/podval/tools/publish/site/siteSettings.js")

  def main(args: Array[String]): Unit =
    SiteOptions.forArgs(args) match
      case Left(message) =>
        Console.err.println(message)
        sys.exit(2)
      case Right(options) =>
        Site.rejectPrettyPrintWithServe(options)
        if options.prettyPrint then
          PrettyPrint.run(options)
        else
          val site: Site = Site(options)
          if options.serve then site.serve() else site.generate()

  def rejectPrettyPrintWithServe(options: SiteOptions): Unit =
    if options.prettyPrint && options.serve then
      throw IllegalArgumentException("--pretty-print does not generate or serve")
