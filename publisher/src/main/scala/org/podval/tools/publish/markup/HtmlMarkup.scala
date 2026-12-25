package org.podval.tools.publish.markup

import org.podval.tools.publish.path.Path
import org.podval.xml.{HtmlXmlWriterConfig, Xml, XmlAttribute, XmlElement, XmlError, XmlParser}
import java.io.File

object HtmlMarkup extends Markup(
  name = "HTML",
  extension = Path.htmlExtension,
  rendersToXml = false,
  xmlWriterConfig = HtmlXmlWriterConfig,
):
  /** Parse an HTML fragment into one root.
    * A single `html` element stays that document when `keepHtmlDocument` is true.
    * Every other fragment is wrapped in a `div`.
    */
  private[markup] def fragmentRoot(
    html: String,
    keepHtmlDocument: Boolean
  ): Either[XmlError, Xml.Element] =
    XmlParser.parseHtmlFragment(html).map: nodes =>
      nodes match
        case Seq(node) if keepHtmlDocument && node.asElement.exists(_.isElement(XmlElement.Html)) =>
          node.asElement.get
        case _ =>
          Xml.element(XmlElement.Div).setChildren(nodes)

  // Unwrap a lone leading <p> in td/li/dd (Asciidoctor and FlexMark both emit these).
  private[markup] def unwrapSpuriousParagraph(element: Xml.Element): Option[Xml.Nodes] =
    val isElementToConvert: Boolean = element.isElement(XmlElement.Td) || element.isElement(XmlElement.Li) || element.isElement(XmlElement.Dd)
    if !isElementToConvert then None else
      val (init, tail) = element.getChildren.span(_.asElement.isEmpty)
      for
        head <- tail.headOption.map(_.asElement.get)
        if head.isElement(XmlElement.P)
      yield
        Seq(element.setChildren(init ++ head.getChildren ++ tail.tail))

  def headerLevel(element: Xml.Element): Option[Int] =
    val qName: String = element.getName.qName
    if !qName.startsWith("h") then None else
      try Some(qName.substring(1).toInt)
      catch case _: NumberFormatException => None

  override def xmlContent(content: String, sourceFile: File): String = content

  override def parse(content: String, sourceFile: File): Either[XmlError, Xml.Element] =
    fragmentRoot(xmlContent(content, sourceFile), keepHtmlDocument = true)

  override def process(
    xml: Xml.Element,
    errorReporter: PageErrorReporter
  ): Markup.Processed =
    val (result: Xml.Element, title: Option[Xml.Element]) = xml.childElements
      .find(element => headerLevel(element).contains(1))
      .fold((xml, None)): h1 =>
        (xml.setChildren(xml.getChildren.filterNot(_ eq h1)), Some(h1))

    // Nest HTML sections once the title ('h1') is removed.
    val nested: Xml.Element = result.setChildren(nestSections(result.getChildren))
    Markup.Processed(HtmlIr.normalize(nested, errorReporter), title)

  // Wrap each HTML section at the top level in a 'div' with class 'section'.
  // Stamp `heading` on the title node. Transplant id from the header to the section.
  // Permalinks and missing ids are added later on the markup-independent IR.

  // Sections are represented by the HTML `h` elements and are not nested.
  // Common for markup formats whose XML representation is actually HTML:
  // HTML itself, Markdown, and AsciiDoc;
  // pure XML markup formats like TEI and DocBook are different.

  // From:
  //   <h2 id="colophon">Colophon</h2>
  //   <p>...</p>
  // To:
  //   <div class="section" id="colophon">
  //     <h2>Colophon</h2>
  //     <p>...</p>
  //   </div>
  private[markup] def nestSections(nodes: Xml.Nodes): Xml.Nodes =
    val headerLevels: Seq[Int] = nodes.flatMap(_.asElement).flatMap(HtmlMarkup.headerLevel)
    if headerLevels.isEmpty then nodes else
      val headerLevel: Int = headerLevels.head
      val (preamble: Xml.Nodes, rest: Xml.Nodes) = nodes.span(
        _.asElement.fold(true)(HtmlMarkup.headerLevel(_).isEmpty)
      )
      val (body: Xml.Nodes, tail: Xml.Nodes) = rest.tail.span(
        _.asElement.fold(true)(HtmlMarkup.headerLevel(_).fold(true)(_ > headerLevel))
      )
      val section: Xml.Element =
        // Transplant the id from the header to the section.
        val header: Xml.Element = rest.head.asElement.get.copyXmlId
        val id: Option[String] = header.getId.filter(_.nonEmpty)
        Section.mark(Xml.element(XmlElement.Div))
          .setId(id)
          .setChildren(Seq(Section.markHeading(header.remove(XmlAttribute.Id))) ++ nestSections(body))

      preamble ++ Seq(section) ++ nestSections(tail)
