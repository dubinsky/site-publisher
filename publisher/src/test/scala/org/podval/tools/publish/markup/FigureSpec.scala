package org.podval.tools.publish.markup

import org.asciidoctor.Asciidoctor
import org.podval.xml.{HtmlXmlWriterConfig, Xml, XmlAttribute, XmlParser, XmlElement}
import org.scalatest.funsuite.AnyFunSuite
import java.io.File

final class FigureSpec extends AnyFunSuite:
  private lazy val asciidoctor: Asciidoctor =
    val result: Asciidoctor = Asciidoctor.Factory.create()
    AsciiDocCiteExtension.register(result)
    result

  private def render(element: Xml.Element): String = HtmlXmlWriterConfig.render(element)

  private def parse(xml: String): Xml.Element = XmlParser.parseXml(xml).toOption.get

  private def fromAsciiDoc(source: String): Xml.Element =
    AsciiDocMarkup.process(
      parse(AsciiDocMarkup.convert(source, File("t.adoc").getAbsoluteFile, asciidoctor)),
      PageErrorReporter.Silent
    ).body

  private def fromMarkdown(source: String): Xml.Element =
    MarkdownMarkup.process(
      parse(MarkdownMarkup.xmlContent(source, File("t.md"))),
      PageErrorReporter.Silent
    ).body

  private def fromTei(source: String): Xml.Element =
    TeiMarkup.process(parse(source), PageErrorReporter.Silent).body

  private def fromDocBook(source: String): Xml.Element =
    DocBookMarkup.process(parse(source), PageErrorReporter.Silent).body

  private def figures(xml: Xml.Element): Seq[Xml.Element] =
    xml.gather(element => Option.when(Figure.is(element))(element)).toSeq

  private def imgs(xml: Xml.Element): Seq[Xml.Element] =
    xml.gather(element => Option.when(element.isElement(XmlElement.Img))(element)).toSeq

  test("Obsidian |WIDTH and |WIDTHxHEIGHT in a Markdown alt set img width and height") {
    val xml: Xml.Element = fromMarkdown("![A square|320](pixel.svg)\n")
    val dumped: String = render(xml)
    val found: Seq[Xml.Element] = imgs(xml)
    assert(found.size == 1, dumped)
    assert(figures(xml).size == 1, dumped)
    assert(found.head.get(XmlAttribute.Alt).contains("A square"), dumped)
    assert(found.head.get("width").contains("320"), dumped)
    assert(found.head.get("height").isEmpty, dumped)
    val both: Xml.Element = fromMarkdown("![A square|320x240](pixel.svg)\n")
    val bothImg: Xml.Element = imgs(both).head
    assert(bothImg.get(XmlAttribute.Alt).contains("A square"), render(both))
    assert(bothImg.get("width").contains("320"), render(both))
    assert(bothImg.get("height").contains("240"), render(both))
    val upper: Xml.Element = fromMarkdown("![A square|320X240](pixel.svg)\n")
    val upperImg: Xml.Element = imgs(upper).head
    assert(upperImg.get("width").contains("320"), render(upper))
    assert(upperImg.get("height").contains("240"), render(upper))
  }

  test("Markdown |0, |320x0, a digits-only alt, and a non-size suffix stay alt text") {
    def altOf(source: String): Xml.Element = imgs(fromMarkdown(source)).head
    val zero: Xml.Element = altOf("![A square|0](pixel.svg)\n")
    assert(zero.get(XmlAttribute.Alt).contains("A square|0"), render(zero))
    assert(zero.get("width").isEmpty, render(zero))
    val flat: Xml.Element = altOf("![A square|320x0](pixel.svg)\n")
    assert(flat.get(XmlAttribute.Alt).contains("A square|320x0"), render(flat))
    assert(flat.get("width").isEmpty, render(flat))
    assert(flat.get("height").isEmpty, render(flat))
    val bare: Xml.Element = altOf("![250](pixel.svg)\n")
    assert(bare.get(XmlAttribute.Alt).contains("250"), render(bare))
    assert(bare.get("width").isEmpty, render(bare))
  }

  test("Markdown image size splits on the last pipe, including inside a link") {
    val last: Xml.Element = fromMarkdown("![A|extra|100](pixel.svg)\n")
    val lastImg: Xml.Element = imgs(last).head
    assert(lastImg.get(XmlAttribute.Alt).contains("A|extra"), render(last))
    assert(lastImg.get("width").contains("100"), render(last))
    assert(lastImg.get("height").isEmpty, render(last))
    val empty: Xml.Element = fromMarkdown("![|100](pixel.svg)\n")
    val emptyImg: Xml.Element = imgs(empty).head
    assert(emptyImg.get(XmlAttribute.Alt).isEmpty, render(empty))
    assert(emptyImg.get("width").contains("100"), render(empty))
    val inline: Xml.Element = fromMarkdown("See ![A|100](pixel.svg) here.\n")
    val inlineDumped: String = render(inline)
    assert(figures(inline).isEmpty, inlineDumped)
    val inlineImg: Xml.Element = imgs(inline).head
    assert(inlineImg.get(XmlAttribute.Alt).contains("A"), inlineDumped)
    assert(inlineImg.get("width").contains("100"), inlineDumped)
    val linked: Xml.Element = fromMarkdown("[![A|320](pixel.svg)](page)\n")
    val linkedDumped: String = render(linked)
    assert(figures(linked).size == 1, linkedDumped)
    val linkedImg: Xml.Element = imgs(linked).head
    assert(linkedImg.get(XmlAttribute.Alt).contains("A"), linkedDumped)
    assert(linkedImg.get("width").contains("320"), linkedDumped)
    val inSentence: Xml.Element = fromMarkdown("See [![A|100](pixel.svg)](page) here.\n")
    val sentenceDumped: String = render(inSentence)
    assert(figures(inSentence).isEmpty, sentenceDumped)
    assert(imgs(inSentence).head.get("width").contains("100"), sentenceDumped)
    assert(imgs(inSentence).head.get(XmlAttribute.Alt).contains("A"), sentenceDumped)
  }

  test("Markdown image size keeps the title caption") {
    val xml: Xml.Element = fromMarkdown("![A|320](pixel.svg \"cap\")\n")
    val dumped: String = render(xml)
    assert(figures(xml).size == 1, dumped)
    assert(dumped.contains("cap"), dumped)
    assert(imgs(xml).head.get("width").contains("320"), dumped)
    assert(imgs(xml).head.get(XmlAttribute.Alt).contains("A"), dumped)
    assert(!dumped.contains("""title="cap""""), dumped)
  }

  test("HTML alt with a pipe is not an image size") {
    val xml: Xml.Element = HtmlMarkup.process(
      parse("""<div><p><img src="pixel.svg" alt="A square|320"/></p></div>"""),
      PageErrorReporter.Silent
    ).body
    val dumped: String = render(xml)
    val found: Xml.Element = imgs(xml).head
    assert(found.get(XmlAttribute.Alt).contains("A square|320"), dumped)
    assert(found.get("width").isEmpty, dumped)
    assert(found.get("height").isEmpty, dumped)
  }

  test("Asciidoctor image:: width and height survive convert") {
    val positional: Xml.Element = fromAsciiDoc("image::pixel.svg[A square, 320, 240]\n")
    val dumped: String = render(positional)
    val found: Seq[Xml.Element] = imgs(positional)
    assert(found.size == 1, dumped)
    assert(found.head.get(XmlAttribute.Alt).contains("A square"), dumped)
    assert(found.head.get("width").contains("320"), dumped)
    assert(found.head.get("height").contains("240"), dumped)
    val named: Xml.Element = fromAsciiDoc("image::pixel.svg[A square, width=320, height=240]\n")
    val namedImg: Xml.Element = imgs(named).head
    assert(namedImg.get("width").contains("320"), render(named))
    assert(namedImg.get("height").contains("240"), render(named))
  }

  test("AsciiDoc image:: with title becomes figure IR") {
    val xml: Xml.Element = fromAsciiDoc(
      """.A figure caption
        |image::pixel.svg[A square]
        |""".stripMargin
    )
    val dumped: String = render(xml)
    val found: Seq[Xml.Element] = figures(xml)
    assert(found.size == 1, dumped)
    assert(found.head.isElement(XmlElement.Figure), dumped)
    assert(dumped.contains("<img"), dumped)
    assert(dumped.contains("pixel.svg"), dumped)
    assert(dumped.contains("""class="figure-caption""""), dumped)
    assert(dumped.contains("A figure caption"), dumped)
    assert(!dumped.contains("imageblock"), dumped)
  }

  test("AsciiDoc image:: without title is still a figure") {
    val xml: Xml.Element = fromAsciiDoc("image::pixel.svg[A square]\n")
    val dumped: String = render(xml)
    assert(figures(xml).size == 1, dumped)
    assert(dumped.contains("pixel.svg"), dumped)
    assert(figures(xml).head.gather(el => Option.when(Figure.isCaption(el))(el)).isEmpty, dumped)
    assert(!dumped.contains("imageblock"), dumped)
  }

  test("AsciiDoc inline image is not a figure") {
    val xml: Xml.Element = fromAsciiDoc("See image:pixel.svg[A square] here.\n")
    val dumped: String = render(xml)
    assert(figures(xml).isEmpty, dumped)
    assert(dumped.contains("<img"), dumped)
    assert(dumped.contains("pixel.svg"), dumped)
  }

  test("Markdown block image with title becomes figure IR") {
    val xml: Xml.Element = fromMarkdown("![A square](pixel.svg \"A Markdown figure\")\n")
    val dumped: String = render(xml)
    val found: Seq[Xml.Element] = figures(xml)
    assert(found.size == 1, dumped)
    assert(dumped.contains("pixel.svg"), dumped)
    assert(dumped.contains("""class="figure-caption""""), dumped)
    assert(dumped.contains("A Markdown figure"), dumped)
    assert(!dumped.contains("""title="A Markdown figure""""), dumped)
    assert(!dumped.contains("<p"), dumped)
  }

  test("Markdown block image without title is still a figure") {
    val xml: Xml.Element = fromMarkdown("![A square](pixel.svg)\n")
    val dumped: String = render(xml)
    assert(figures(xml).size == 1, dumped)
    assert(dumped.contains("pixel.svg"), dumped)
    assert(figures(xml).head.gather(el => Option.when(Figure.isCaption(el))(el)).isEmpty, dumped)
  }

  test("Markdown inline image is not a figure") {
    val xml: Xml.Element = fromMarkdown("See ![A square](pixel.svg) here.\n")
    val dumped: String = render(xml)
    assert(figures(xml).isEmpty, dumped)
    assert(dumped.contains("<img"), dumped)
    assert(dumped.contains("pixel.svg"), dumped)
  }

  test("HTML figure without class gets class figure") {
    val xml: Xml.Element = HtmlMarkup.process(
      parse("""<div><figure><img src="pixel.svg" alt="A square"/><figcaption>HTML figure</figcaption></figure></div>"""),
      PageErrorReporter.Silent
    ).body
    val dumped: String = render(xml)
    assert(figures(xml).size == 1, dumped)
    assert(dumped.contains("""class="figure""""), dumped)
    assert(dumped.contains("""class="figure-caption""""), dumped)
    assert(dumped.contains("HTML figure"), dumped)
  }

  test("HTML that is already IR is unchanged by HtmlMarkup.process") {
    val ir: Xml.Element = parse(
      """<div><figure class="figure"><img src="pixel.svg" alt="A square"/>
        |<figcaption class="figure-caption">already</figcaption></figure></div>"""
    )
    val processed: Xml.Element = HtmlMarkup.process(ir, PageErrorReporter.Silent).body
    val dumped: String = render(processed)
    assert(figures(processed).size == 1, dumped)
    assert(dumped.contains("already"), dumped)
    assert(dumped.contains("pixel.svg"), dumped)
  }

  test("TEI figure with graphic and head becomes figure IR; graphic is img") {
    val xml: Xml.Element = fromTei(
      """<div>
        |<figure xml:id="fig1">
        |  <head>A TEI figure</head>
        |  <graphic url="pixel.svg"/>
        |</figure>
        |</div>""".stripMargin
    )
    val dumped: String = render(xml)
    val found: Seq[Xml.Element] = figures(xml)
    assert(found.size == 1, dumped)
    assert(found.head.getId.contains("fig1"), dumped)
    assert(dumped.contains("<img"), dumped)
    assert(dumped.contains("pixel.svg"), dumped)
    assert(dumped.contains("A TEI figure"), dumped)
    assert(dumped.contains("""class="figure-caption""""), dumped)
    assert(!dumped.contains("<image"), dumped)
    assert(!dumped.contains("<graphic"), dumped)
    assert(!dumped.contains("<tei-head"), dumped)
  }

  test("TEI graphic outside figure is still img") {
    val xml: Xml.Element = fromTei("""<div><p>See <graphic url="pixel.svg"/>.</p></div>""")
    val dumped: String = render(xml)
    assert(figures(xml).isEmpty, dumped)
    assert(dumped.contains("<img"), dumped)
    assert(dumped.contains("pixel.svg"), dumped)
    assert(!dumped.contains("<image"), dumped)
  }

  test("DocBook figure with imagedata and title becomes figure IR") {
    val xml: Xml.Element = fromDocBook(
      """<article>
        |<figure xml:id="fig1">
        |  <title>A DocBook figure</title>
        |  <mediaobject><imageobject><imagedata fileref="pixel.svg"/></imageobject></mediaobject>
        |</figure>
        |</article>""".stripMargin
    )
    val dumped: String = render(xml)
    val found: Seq[Xml.Element] = figures(xml)
    assert(found.size == 1, dumped)
    assert(found.head.getId.contains("fig1"), dumped)
    assert(dumped.contains("<img"), dumped)
    assert(dumped.contains("pixel.svg"), dumped)
    assert(dumped.contains("A DocBook figure"), dumped)
    assert(dumped.contains("""class="figure-caption""""), dumped)
    assert(!dumped.contains("<imagedata"), dumped)
    assert(!dumped.contains("<mediaobject"), dumped)
    assert(!dumped.contains("db-class"), dumped)
  }

  test("DocBook inline imagedata is not a figure") {
    val xml: Xml.Element = fromDocBook(
      """<article><para>See <inlinemediaobject><imageobject><imagedata fileref="pixel.svg"/></imageobject></inlinemediaobject>.</para></article>"""
    )
    val dumped: String = render(xml)
    assert(figures(xml).isEmpty, dumped)
    assert(dumped.contains("<img"), dumped)
    assert(dumped.contains("pixel.svg"), dumped)
  }
