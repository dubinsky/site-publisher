package org.podval.tools.publish.markup

import org.podval.tools.publish.page.FrontMatter
import org.podval.tools.publish.prose.ProseFormatter
import org.podval.tools.publish.site.{PageError, PageErrorReporter, Path, Site}
import org.podval.tools.publish.util.Files
import org.podval.xml.{Xml, XmlWriterConfig, XmlParser}
import java.io.File

abstract class Markup(
  final val name: String,
  // Native-source layout. Published pages render with TeiHtmlXmlWriterConfig.
  final val xmlWriterConfig: XmlWriterConfig,
  final val extension: String,
  additionalExtensions: Set[String] = Set.empty,
  rendersToXml: Boolean
) derives CanEqual:
  final override def toString: String = name

  final val extensions: Set[String] = additionalExtensions + extension

  /** Pretty-print walks these extensions. Page scan uses the same set. */
  def proseFormatter: Option[ProseFormatter] = None

  def rootElements: Set[String] = Set.empty

  def xmlContent(content: String, sourceFile: File): String

  /** Process raw parsed XML:
    * - clean it up (AsciiDoc div soup etc.)
    * - nest HTML sections
    * - convert footnotes into common format
    * - extract title
    *
    * IR: TEI and DocBook emit the shared IR in their converters.
    * Markdown, AsciiDoc, and HTML finish in `HtmlIr.normalize` (`HtmlMarkup.process`).
    * `Strike.normalize` must not see a TEI tree. TEI `s` is a sentence, and that pass would rename it to `del`.
    */
  def process(xml: Xml.Element, errorReporter: PageErrorReporter): Markup.Processed

  final def readAndParse(
    site: Site,
    sourcePath: Path,
    frontMatterStandAlone: Option[Path],
    message: String,
    firstReading: Boolean,
    recordErrors: Boolean = true
  ): (FrontMatter, Xml.Element) =
    site.log.debug(s"$message: $sourcePath")

    def record(kind: PageError.Kind, message: String, cause: Option[Throwable] = None): Unit =
      if recordErrors then site.error(sourcePath, kind, message, cause)

    def malformed(error: Throwable, body: String): Xml.Element =
      Xml
        .element(name)
        .addClass(s"malformed-$name")
        .setText(s"malformed $name: $error\n$body")

    val sourceFile: File = site.sourceFile(sourcePath)
    Files.readUtf8(sourceFile) match
      case Left(error) =>
        if firstReading then
          record(
            PageError.MalformedXml,
            s"malformed XML ($name)",
            Some(error)
          )
        (FrontMatter.empty, malformed(error, ""))
      case Right(sourceContent) =>
        val (frontMatterInternalContent: Option[String], content: String) = FrontMatter.split(sourceContent)
        val frontMatterStandAloneContent: Option[String] =
          frontMatterStandAlone.map(site.sourceFile).flatMap: file =>
            Files.readUtf8(file) match
              case Right(text) => Some(text)
              case Left(error) =>
                if firstReading then
                  record(
                    PageError.MalformedFrontMatter,
                    s"Malformed FrontMatter: not UTF-8",
                    Some(error)
                  )
                None
        val standAloneBad: Boolean = frontMatterStandAlone.isDefined && frontMatterStandAloneContent.isEmpty

        if frontMatterInternalContent.isDefined && frontMatterStandAloneContent.isDefined && firstReading then
          record(
            PageError.AmbiguousFrontMatter,
            s"Ambiguous FrontMatter: both internal [$frontMatterInternalContent] and standalone [$frontMatterStandAloneContent] found"
          )

        val frontMatterContent: Option[String] = frontMatterInternalContent.orElse(frontMatterStandAloneContent)

        val frontMatter: FrontMatter =
          if standAloneBad && frontMatterInternalContent.isEmpty then FrontMatter.empty
          else
            FrontMatter.parse(frontMatterContent) match
              case Right(frontMatter) =>
                if firstReading && frontMatter.asset && frontMatterInternalContent.isDefined then
                  record(
                    PageError.InvalidAsset,
                    "asset: true is only valid in standalone front matter"
                  )
                frontMatter
              case Left(error) =>
                if firstReading then
                  record(
                    PageError.MalformedFrontMatter,
                    s"Malformed FrontMatter: [$frontMatterContent]",
                    Some(error)
                  )
                FrontMatter.empty

        val xmlString: String = xmlContent(content, sourceFile)

        val xml: Xml.Element = XmlParser.parse(xmlString, isXml = rendersToXml) match
          case Right(xml) =>
            xml
          case Left(error) =>
            if firstReading then
              record(
                PageError.MalformedXml,
                s"malformed XML ($name)",
                Some(error)
              )
            malformed(error, xmlString)

        (frontMatter, xml)

object Markup:
  final case class Processed(body: Xml.Element, title: Option[Xml.Element])

  // Known markup languages.
  // Note: some XmlLike markups can have extensions other than `.xml`.
  lazy val all: Seq[Markup] = Seq(
    HtmlMarkup,
    MarkdownMarkup,
    AsciiDocMarkup,
    TeiMarkup,
    DocBookMarkup
  )

  // `.xml` may be shared by XML dialects (disambiguated by root element).
  private lazy val forExtension: Map[String, Markup] =
    val pairs: Seq[(String, Markup)] = all.flatMap(markup => markup.extensions.map(_ -> markup))
    requireNoOverlap(pairs.filterNot(_._1 == XmlMarkup.extension), "file extensions")
    pairs.toMap

  def forExtension(extension: String): Option[Markup] = forExtension.get(extension)

  private lazy val forElement: Map[String, Markup] =
    val pairs: Seq[(String, Markup)] = all.flatMap(markup => markup.rootElements.map(_ -> markup))
    requireNoOverlap(pairs, "root elements")
    pairs.toMap

  def forElement(element: String): Option[Markup] = forElement.get(element)

  private def requireNoOverlap(pairs: Seq[(String, Markup)], what: String): Unit =
    val overlaps: Map[String, Seq[Markup]] = pairs
      .groupMap(_._1)(_._2)
      .filter((_, markups) => markups.distinct.size > 1)
    require(
      overlaps.isEmpty,
      s"$what overlap between markups: " +
        overlaps
          .map((key, markups) => s"$key -> ${markups.map(_.name).mkString(", ")}")
          .mkString("; ")
    )
