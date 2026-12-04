package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.markup.{LanguageCode, Markup}
import org.podval.tools.publish.site.{FileName, PageError, PageErrorReporter, Path}
import org.podval.xml.Xml
import scala.ref.SoftReference

final class PageSource(
  val page: MarkupPage,
  val markup: Markup,
  val sourcePath: Path,
  val frontMatterStandAlone: Option[Path],
  val recordParseErrors: Boolean = true
) extends PageErrorReporter:
  val fileName: FileName = FileName(sourcePath.fileName)

  // A nested `content` read must not clear this before the outer parse finishes.
  private var quietDepth: Int = 0

  override def error(
    kind: PageError.Kind,
    message: String,
    cause: Option[Throwable] = None
  ): Unit =
    if quietDepth > 0 then ()
    else page.site.error(
      sourcePath,
      kind,
      message,
      cause
    )

  override def languageSpec: Language.Spec = page.site.languageSpec

  override def teiDefaultCalendarIsJulian: Boolean = page.site.teiDefaultCalendarIsJulian

  private var documentLanguageVar: Option[LanguageCode] = None

  /** Stored before conversion so `lang` and the chrome comparison share one code. */
  def setDocumentLanguage(code: LanguageCode): Unit = documentLanguageVar = Some(code)

  def documentLanguage: Option[LanguageCode] = documentLanguageVar

  /** Document code before the site fallback. Absent when the file declares nothing. */
  private var fileLanguageVar: Option[LanguageCode] = None

  def setFileLanguage(code: Option[LanguageCode]): Unit = fileLanguageVar = code

  def fileLanguage: Option[LanguageCode] = fileLanguageVar

  private var languageDisagreementVar: Boolean = false

  /** The file's own signals already disagree. The reading check must not add a second error. */
  def languageDisagrees: Boolean = languageDisagreementVar

  def markLanguageDisagreement(): Unit = languageDisagreementVar = true

  override def interfaceChrome: Option[(String, String)] =
    documentLanguage.filter(_.code != page.interfaceCode).map(_ => (page.interfaceCode, page.interfaceDir))

  private var contentVar: Option[SoftReference[PageContent]] = None
  private var pinned: Option[PageContent] = None
  private var permalinkReported: Boolean = false

  def cache(
    frontMatter: FrontMatter,
    xml: Xml.Element,
    firstReading: Boolean = true
  ): PageContent =
    frontMatter.permalink match
      case Some(FrontMatter.Permalink.Relative(raw)) if !permalinkReported =>
        permalinkReported = true
        error(PageError.Permalink, s"permalink must be absolute: $raw")
      case _ =>
    val result: PageContent = PageContent(this, frontMatter, xml, firstReading)
    contentVar = Some(SoftReference(result))
    result

  def content: PageContent =
    val quiet: Boolean = !recordParseErrors
    if quiet then quietDepth += 1
    try pinned.getOrElse(loadContent())
    finally if quiet then quietDepth -= 1

  // `content`, not `loadContent`: a quiet miss must stay inside the bracket.
  def pin(): Unit =
    pinned = Some(content)

  private def loadContent(): PageContent =
    def readParseAndCache(message: String, firstReading: Boolean): PageContent =
      MarkupRead.read(
        markup = markup,
        site = page.site,
        sourcePath = sourcePath,
        frontMatterStandAlone = frontMatterStandAlone,
        message = message,
        firstReading = firstReading,
        recordErrors = recordParseErrors
      ) match
        case MarkupRead.Parsed(frontMatter, xml) =>
          cache(frontMatter, xml, firstReading)
        case MarkupRead.Malformed(frontMatter, detail) =>
          cache(frontMatter, fallbackBody(markup, detail), firstReading)

    contentVar match
      case None => readParseAndCache("Reading", firstReading = recordParseErrors)
      case Some(reference) => reference.get match
        case None => readParseAndCache("Re-reading evicted", firstReading = false)
        case Some(cached) => cached

  private def fallbackBody(markup: Markup, detail: String): Xml.Element =
    Xml.element(markup.name).addClass(s"malformed-${markup.name}").setText(detail)

  /** Source before `process`. The published TEI is stamped from this, not from the HTML tree. */
  def readRaw(): MarkupRead =
    MarkupRead.read(
      markup = markup,
      site = page.site,
      sourcePath = sourcePath,
      frontMatterStandAlone = frontMatterStandAlone,
      message = "Reading TEI to publish",
      firstReading = false
    )
