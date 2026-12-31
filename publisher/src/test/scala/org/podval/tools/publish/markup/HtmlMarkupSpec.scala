package org.podval.tools.publish.markup

import org.podval.xml.{HtmlXmlWriterConfig, Xml, XmlParser, XmlElement}
import org.scalatest.funsuite.AnyFunSuite
import zio.blocks.chunk.Chunk
import java.io.File

final class HtmlMarkupSpec extends AnyFunSuite:
  test("parse wraps a multi-root HTML fragment in a div") {
    val xml: Xml.Element = HtmlMarkup.parseOrThrow("<p>a</p><p>b</p>", File("t.html"))
    assert(xml.isElement(XmlElement.Div))
    assert(xml.childElements.map(_.getName.localName) == Seq("p", "p"))
    assert(xml.childElements.map(_.getText) == Seq("a", "b"))
  }

  test("parse keeps a single html document as the root") {
    val xml: Xml.Element = HtmlMarkup.parseOrThrow(
      "<html lang=\"en\"><head><title>t</title></head><body><p>a</p></body></html>",
      File("t.html")
    )
    assert(xml.isElement(XmlElement.Html))
    assert(xml.get("lang").contains("en"))
    assert(xml.childElements.map(_.getName.localName) == Seq("head", "body"))
  }

  test("parse keeps an HTML5 table body") {
    val xml: Xml.Element = HtmlMarkup.parseOrThrow(
      "<table><tr><td>a</td></tr></table>",
      File("t.html")
    )
    assert(xml.isElement(XmlElement.Div))
    val table: Xml.Element = xml.childElements.head
    assert(table.isNamed("table"))
    assert(table.childElements.map(_.getName.localName) == Seq("tbody"))
  }

  test("nestSections wraps headings and transplants id off the header") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow(
      """<div><h2 id="colophon">Colophon</h2><p>body</p></div>"""
    )
    val nested: Xml.Element = xml.setChildren(HtmlMarkup.nestSections(xml.getChildren))
    val rendered: String = HtmlXmlWriterConfig.render(nested)
    assert(rendered.contains("""class="section""""))
    assert(rendered.contains("""class="heading""""))
    assert(rendered.contains("""id="colophon""""))
    assert(rendered.contains("Colophon"))
    assert(!rendered.contains("""<h2 id="colophon""""))
    assert(!rendered.contains("""class="anchor""""))
    val heading: Xml.Element = nested.gather(el => Option.when(el.isNamed("h2"))(el)).head
    assert(heading.getId.isEmpty, rendered)
    assert(!rendered.contains("""id="""""), rendered)
  }

  test("nestSections leaves a heading with no id without an id attribute") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow(
      """<div><h2>Colophon</h2><p>body</p></div>"""
    )
    val nested: Xml.Element = xml.setChildren(HtmlMarkup.nestSections(xml.getChildren))
    val rendered: String = HtmlXmlWriterConfig.render(nested)
    val heading: Xml.Element = nested.gather(el => Option.when(el.isNamed("h2"))(el)).head
    assert(heading.getId.isEmpty, rendered)
    assert(!rendered.contains("""id="""""), rendered)
  }

  test("addLinks wraps heading children in a self-link") {
    val header: Xml.Element = Xml.element("h2").setChildren(Chunk(Xml.text("Notes")))
    val rendered: String = HtmlXmlWriterConfig.render(Section.addLinks(header, "notes"))
    assert(rendered.contains("""href="#notes""""))
    assert(rendered.contains("Notes"))
    assert(rendered.contains("""aria-hidden="true""""))
    assert(rendered.contains("""class="link""""))
  }

  test("addLinks does not nest anchors when the heading already contains a link") {
    val inner: Xml.Element = Xml.element(XmlElement.A).setHref("#term").setChildren(Chunk(Xml.text("Tisha B’Av")))
    val header: Xml.Element = Xml.element("h2").setChildren(Chunk(inner))
    val rendered: String = HtmlXmlWriterConfig.render(Section.addLinks(header, "tisha-b-av"))
    assert(rendered.contains("""class="anchor""""))
    assert(rendered.contains("""href="#tisha-b-av""""))
    assert(!rendered.contains("""class="link""""))
    assert(rendered.contains("""href="#term""""))
  }
