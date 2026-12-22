package org.podval.tools.publish.markup

import org.podval.tools.publish.prose.ProseFormatter
import org.podval.xml.{Xml, XmlError, XmlParser, XmlWriterConfig}
import java.io.File

abstract class Markup(
  final val name: String,
  // Native-source layout. Published pages render with TeiHtmlXmlWriterConfig.
  final val xmlWriterConfig: XmlWriterConfig,
  final val extension: String,
  additionalExtensions: Set[String] = Set.empty,
  private[publish] val rendersToXml: Boolean
) derives CanEqual:
  final override def toString: String = name

  final val extensions: Set[String] = additionalExtensions + extension

  def formatter: Option[ProseFormatter] = None

  def rootElements: Set[String] = Set.empty

  def xmlContent(content: String, sourceFile: File): String

  /** Parse `xmlContent` into the element `process` receives.
    * XML dialects use `parseXml`. HTML, Markdown, and AsciiDoc use `parseHtmlFragment`.
    */
  def parse(content: String, sourceFile: File): Either[XmlError, Xml.Element] =
    val text: String = xmlContent(content, sourceFile)
    if rendersToXml then XmlParser.parseXml(text)
    else HtmlMarkup.fragmentRoot(text, keepHtmlDocument = false)

  def parseOrThrow(content: String, sourceFile: File): Xml.Element =
    parse(content, sourceFile).fold(throw _, identity)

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
