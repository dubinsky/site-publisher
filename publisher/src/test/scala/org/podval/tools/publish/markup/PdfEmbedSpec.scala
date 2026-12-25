package org.podval.tools.publish.markup

import org.podval.xml.{HtmlXmlWriterConfig, Xml, XmlParser, XmlElement}
import org.scalatest.funsuite.AnyFunSuite
import java.io.File

final class PdfEmbedSpec extends AnyFunSuite:
  private def render(element: Xml.Element): String = HtmlXmlWriterConfig.render(element)

  private def parse(xml: String): Xml.Element = XmlParser.parseXmlOrThrow(xml)

  private def fromMarkdown(source: String): Xml.Element =
    MarkdownMarkup.process(
      MarkdownMarkup.parseOrThrow(source, File("t.md")),
      PageErrorReporter.Silent
    ).body

  private def embeds(xml: Xml.Element): Seq[Xml.Element] =
    xml.gather(element => Option.when(PdfEmbed.is(element))(element)).toSeq

  private final class RecordingReporter extends PageErrorReporter:
    var errors: Seq[(PageErrorKind, String)] = Seq.empty
    override def error(
      kind: PageErrorKind,
      message: String,
      cause: Option[Throwable] = None
    ): Unit =
      errors = errors :+ (kind -> message)

  test("fromRef with page and height") {
    val target: WikiLink.Target = WikiLink.Target(
      transclude = true,
      target = WikiLink.Ref("sample.pdf", Some("page=2&height=480")),
      pixels = None,
      title = Some("Handout")
    )
    val xml: Xml.Element = PdfEmbed.fromRef(target, Xml.element(XmlElement.A))
    val dumped: String = render(xml)
    assert(PdfEmbed.is(xml), dumped)
    assert(dumped.contains("""data="sample.pdf#page=2""""), dumped)
    assert(dumped.contains("""type="application/pdf""""), dumped)
    assert(dumped.contains("""class="pdf-embed-link""""), dumped)
    assert(dumped.contains("Open PDF: Handout"), dumped)
    assert(dumped.contains("--pdf-embed-height: 480px"), dumped)
    val px: Xml.Element = PdfEmbed.fromRef(
      target.copy(target = target.target.copy(fragment = Some("page=2&height=480px"))),
      Xml.element(XmlElement.A)
    )
    assert(render(px).contains("--pdf-embed-height: 480px"), render(px))
    val objects: Seq[Xml.Element] = xml.gather(el => Option.when(el.isNamed("object"))(el)).toSeq
    assert(objects.size == 1, dumped)
    assert(objects.head.gather(el => Option.when(el.isA)(el)).nonEmpty, dumped)
  }

  test("wiki pixel pipe keeps page, height, and the raw label") {
    val target: WikiLink.Target = WikiLink.parseTarget("![[file.pdf#page=2&height=480|320X240]]").get
    assert(target.path == "file.pdf")
    assert(target.fragment.contains("page=2&height=480"))
    assert(target.pixels.map(_.raw).contains("320X240"))
    assert(target.title.isEmpty)
    val made: Xml.Element = WikiLink.make(target)
    assert(made.get("data-wiki-label").contains("320X240"))
    assert(made.get("data-wiki-width").contains("320"))
    assert(made.get("data-wiki-height").contains("240"))
    assert(made.getText == "![[320X240]]")
    val embedded: Xml.Element = WikiLink.embed(made, target.ref).get
    val dumped: String = render(embedded)
    assert(dumped.contains("""data="file.pdf#page=2""""), dumped)
    assert(dumped.contains("--pdf-embed-height: 480px"), dumped)
    assert(dumped.contains("Open PDF: 320X240"), dumped)
    assert(!dumped.contains("Open PDF: file.pdf"), dumped)
    assert(!dumped.contains("Open PDF: 320x240"), dumped)
    // Filename text would make embedLabel return the file name, so the label has to come from the pixel token.
    val filenameText: Xml.Element = made.setText("![[file.pdf]]")
    val fromAttribute: String = render(WikiLink.embed(filenameText, target.ref).get)
    assert(fromAttribute.contains("""data="file.pdf#page=2""""), fromAttribute)
    assert(fromAttribute.contains("--pdf-embed-height: 480px"), fromAttribute)
    assert(fromAttribute.contains("Open PDF: 320X240"), fromAttribute)
    assert(!fromAttribute.contains("Open PDF: file.pdf"), fromAttribute)
    assert(!fromAttribute.contains("Open PDF: 320x240"), fromAttribute)
  }

  test("a numeric label does not set pdf height") {
    val anchor: Xml.Element = Xml
      .element(XmlElement.A)
      .addClass("wiki-link")
      .addClass("transclude")
      .setHref("file.pdf")
      .set("data-wiki-label", "640")
      .set("data-wiki-width", "320")
      .setText("![[file.pdf]]")
    val embedded: Xml.Element = WikiLink.embed(anchor, "file.pdf").get
    val dumped: String = render(embedded)
    assert(PdfEmbed.is(embedded), dumped)
    assert(dumped.contains("Open PDF: 640"), dumped)
    assert(!dumped.contains("--pdf-embed-height"), dumped)
  }

  test("WikiLink.embed of a pdf transclusion") {
    val a: Xml.Element = Xml
      .element(XmlElement.A)
      .addClass("wiki-link")
      .addClass("transclude")
      .setHref("sample.pdf#page=3")
      .setText("![[sample.pdf#page=3]]")
    val embedded: Xml.Element = WikiLink.embed(a, "sample.pdf#page=3").get
    val dumped: String = render(embedded)
    assert(PdfEmbed.is(embedded), dumped)
    assert(dumped.contains("""data="sample.pdf#page=3""""), dumped)
    assert(dumped.contains("sample.pdf"), dumped)
  }

  test("WikiLink.embed uses alias as label") {
    val a: Xml.Element = Xml
      .element(XmlElement.A)
      .addClass("wiki-link")
      .addClass("transclude")
      .setHref("sample.pdf")
      .setText("![[Handout]]")
    val embedded: Xml.Element = WikiLink.embed(a, "sample.pdf").get
    val dumped: String = render(embedded)
    assert(dumped.contains("Open PDF: Handout"), dumped)
  }

  test("HTML object becomes pdf-embed IR") {
    val xml: Xml.Element = HtmlIr.normalize(
      parse("""<div><object data="sample.pdf" type="application/pdf"></object></div>""")
    )
    val dumped: String = render(xml)
    assert(embeds(xml).size == 1, dumped)
    assert(dumped.contains("""class="pdf-embed-link""""), dumped)
    assert(dumped.contains("sample.pdf"), dumped)
  }

  test("HTML that is already IR is unchanged") {
    val ir: Xml.Element = PdfEmbed.make("sample.pdf", "already")
    val wrapped: Xml.Element = Xml.element(XmlElement.Div).setChildren(zio.blocks.chunk.Chunk(ir))
    val processed: Xml.Element = HtmlIr.normalize(wrapped)
    val dumped: String = render(processed)
    assert(embeds(processed).size == 1, dumped)
    assert(dumped.contains("already"), dumped)
  }

  test("invalid PDF page and height are reported and omitted") {
    val reporter: RecordingReporter = RecordingReporter()
    val target: WikiLink.Target = WikiLink.Target(
      transclude = true,
      target = WikiLink.Ref("sample.pdf", Some("page=0&height=10em")),
      pixels = None,
      title = None
    )
    val xml: Xml.Element = PdfEmbed.fromRef(target, Xml.element(XmlElement.A), reporter)
    val dumped: String = render(xml)
    assert(dumped.contains("""data="sample.pdf""""), dumped)
    assert(!dumped.contains("#page="), dumped)
    assert(!dumped.contains("--pdf-embed-height"), dumped)
    assert(!dumped.contains("10em"), dumped)
    assert(reporter.errors.map(_._1) == Seq(PageErrorKind.InvalidAttribute, PageErrorKind.InvalidAttribute), reporter.errors)
    assert(reporter.errors.map(_._2) == Seq("invalid PDF page '0'", "invalid PDF height '10em'"), reporter.errors)
    val injected: RecordingReporter = RecordingReporter()
    val css: Xml.Element = PdfEmbed.make("sample.pdf", "sample.pdf", Some("480px; background: red"), injected)
    assert(!render(css).contains("background"), render(css))
    assert(injected.errors.map(_._2) == Seq("invalid PDF height '480px; background: red'"), injected.errors)
  }

  test("Markdown wiki embed stub is a transclude link until PageContent") {
    val xml: Xml.Element = fromMarkdown("See ![[sample.pdf]] here.\n")
    val dumped: String = render(xml)
    assert(embeds(xml).isEmpty, dumped)
    assert(dumped.contains("wiki-link"), dumped)
    assert(dumped.contains("transclude"), dumped)
    assert(dumped.contains("sample.pdf"), dumped)
  }
