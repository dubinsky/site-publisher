package org.podval.tools.publish.markup

import org.podval.xml.{HtmlXmlWriterConfig, Xml, XmlParser, XmlElement}
import org.scalatest.funsuite.AnyFunSuite
import java.io.File

final class AsciiDocSpec extends AnyFunSuite:
  private def cleanupXml(input: String): Xml.Element =
    AsciiDocMarkup.cleanup(XmlParser.parseXmlOrThrow(input))

  private def cleanup(input: String): String =
    HtmlXmlWriterConfig.render(cleanupXml(input))

  private def process(source: String): Xml.Element =
    AsciiDocMarkup.process(
      AsciiDocMarkup.parseOrThrow(source, File("t.adoc").getAbsoluteFile),
      PageErrorReporter.Silent
    ).body

  private def render(element: Xml.Element): String =
    HtmlXmlWriterConfig.render(element)

  private def harvest(xml: Xml.Element): (Map[String, Footnote], Xml.Element) =
    Footnote.harvest(xml)

  private def isItem(rendered: String, id: String, cssClass: String): Boolean =
    rendered.contains(s"""<div class="$cssClass" id="$id">""") ||
    rendered.contains(s"""<div id="$id" class="$cssClass">""")

  test("glossary term ids are hoisted onto glossary-item and each term is grouped") {
    val cleaned: Xml.Element = cleanupXml(
      """<div class="dlist glossary">
        |<dl>
        |<dt><a id="posuk"></a>posuk</dt>
        |<dd><p>verse</p></dd>
        |<dt><a id="akdamus"></a>akdamus</dt>
        |<dt><a id="rasha"></a>rasha</dt>
        |<dd><p>sinner</p></dd>
        |<dt>loose earth</dt>
        |<dd><p>the slug</p></dd>
        |</dl>
        |</div>
        |""".stripMargin
    )
    val rendered: String = HtmlXmlWriterConfig.render(cleaned)
    assert(isItem(rendered, "posuk", "glossary-item"))
    assert(isItem(rendered, "akdamus", "glossary-item"))
    assert(isItem(rendered, "rasha", "glossary-item"))
    assert(isItem(rendered, "loose-earth", "glossary-item"))
    assert(rendered.contains("""class="glossary""""))
    assert(!rendered.contains("dlist"))
    assert(!rendered.contains("dlist-item"))
    assert(rendered.contains("<dt>posuk</dt>"))
    assert(rendered.contains("<dt>akdamus</dt>"))
    assert(rendered.contains("<dt>rasha</dt>"))
    assert(rendered.contains("<dt>loose earth</dt>"))
    assert(rendered.contains("<dd>verse</dd>"))
    assert(rendered.contains("<dd>sinner</dd>"))
    assert(rendered.contains("<dd>the slug</dd>"))
    assert(!rendered.contains("<dd><p>"))
    assert(!rendered.contains("""<a id="posuk">"""))
    assert(!rendered.contains("""<a id="akdamus">"""))
    assert(!rendered.contains("""<a id="rasha">"""))
    assert(!rendered.contains("""<dt id="posuk">"""))
    assert(!rendered.contains("""<dt id="rasha">"""))
    assert(!rendered.contains("""id="""""), rendered)
    cleaned.gather(el => Option.when(el.isNamed("dt"))(el)).foreach: term =>
      assert(term.getId.isEmpty, rendered)
  }

  test("non-glossary description lists are left as Asciidoctor emitted them") {
    val rendered: String = cleanup(
      """<div class="dlist">
        |<dl>
        |<dt><a id="cpu"></a>CPU</dt>
        |<dd><p>processor</p></dd>
        |</dl>
        |</div>
        |""".stripMargin
    )
    assert(rendered.contains("""<a id="cpu">"""))
    assert(rendered.contains("<dt>"))
    assert(rendered.contains("<dd>processor</dd>"))
    assert(!rendered.contains("glossary-item"))
    assert(!rendered.contains("dlist-item"))
    assert(!isItem(rendered, "cpu", "glossary-item"))
  }

  test("empty id anchors with href are left in place") {
    val rendered: String = cleanup(
      """<div>
        |<dl>
        |<dt><a id="stay" href="#other"></a>term</dt>
        |<dd><p>def</p></dd>
        |</dl>
        |</div>
        |""".stripMargin
    )
    assert(rendered.contains("""<a id="stay" href="#other">"""))
    assert(rendered.contains("<dd>def</dd>"))
    assert(!rendered.contains("<dd><p>"))
    assert(!rendered.contains("""<dt id="stay">"""))
    assert(!isItem(rendered, "stay", "glossary-item"))
  }

  test("footnote:[A note.] becomes footnote IR") {
    val xml: Xml.Element = process("See this footnote:[A note.]\n")
    val dumped: String = render(xml)
    val ids: Seq[String] = Footnote.linkIds(xml).toSeq
    assert(ids.size == 1, dumped)
    val bodies: Seq[Xml.Element] = xml.gather( element =>
      Option.when(Footnote.isBody(element))(element)
    ).toSeq
    assert(bodies.size == 1, dumped)
    assert(Footnote.getCorrelationId(bodies.head) == ids.head, dumped)
    assert(dumped.contains("A note"), dumped)
    assert(!dumped.contains("_footnoteref"), dumped)
    assert(!dumped.contains("_footnotedef"), dumped)
    assert(!dumped.contains("""id="footnotes""""), dumped)
    val (notes, stripped) = harvest(xml)
    assert(notes.size == 1)
    assert(Xml.toString(notes.values.head.nodes).contains("A note"))
    assert(!render(stripped).contains("""id="footnotes""""), render(stripped))
  }

  test("a footnote body has no leading space") {
    val xml: Xml.Element = process("See this footnote:[A note.]\n")
    val bodies: Seq[Xml.Element] = xml.gather(element =>
      Option.when(Footnote.isBody(element))(element)
    ).toSeq
    assert(bodies.size == 1, render(xml))
    assert(bodies.head.getText.startsWith("A note."), render(xml))
  }

  test("footnote:fn[] reuses one body for two links") {
    val xml: Xml.Element = process(
      """See this footnote:fn[Same note.] later footnote:fn[].
        |""".stripMargin
    )
    val dumped: String = render(xml)
    val ids: Seq[String] = Footnote.linkIds(xml).toSeq
    assert(ids.size == 2, dumped)
    assert(ids.toSet.size == 1, dumped)
    val bodies: Seq[Xml.Element] = xml.gather( element =>
      Option.when(Footnote.isBody(element))(element)
    ).toSeq
    assert(bodies.size == 1, dumped)
    assert(dumped.contains("Same note"), dumped)
    val (notes, _) = harvest(xml)
    assert(notes.size == 1)
    assert(Xml.toString(notes.values.head.nodes).contains("Same note"))
    val finished: Xml.Element = Footnote.finish(xml, PageErrorReporter.Silent)
    val finishedDump: String = render(finished)
    assert(finishedDump.contains("""id="_footnote_src_1""""), finishedDump)
    assert(finishedDump.contains("""id="_footnote_src_1_2""""), finishedDump)
    assert(finishedDump.contains("""href="#_footnote_src_1_2""""), finishedDump)
  }

  test("footnote after unconstrained emphasis with no source space has no separating HTML space") {
    val xml: Xml.Element = process("**this**footnote:[A note.]\n")
    val (notes, harvested) = harvest(xml)
    val resolved: Xml.Element = harvested.transform(el =>
      Footnote.resolveLink(el, notes, notes, attachTip = true, PageErrorReporter.Silent)
    )
    val dumped: String = HtmlXmlWriterConfig.render(resolved, 40)
    val compact: String = dumped.replaceAll("\\s+", " ").replace("= ", "=")
    assert(compact.contains("""</strong><span class="footnote-ref""""), dumped)
    assert(!compact.contains("""</strong> <span class="footnote-ref""""), dumped)
  }

  test("cleanup drops class bare and keeps another role") {
    val plain: Xml.Element = process("See https://example.org for more.\n")
    val plainDump: String = render(plain)
    val plainLinks: Seq[Xml.Element] = plain.gather(element =>
      Option.when(element.isElement(XmlElement.A) && element.getHref.contains("https://example.org"))(element)
    ).toSeq
    assert(plainLinks.size == 1, plainDump)
    assert(plainLinks.head.getClasses.isEmpty, plainDump)
    assert(plainLinks.head.getText.contains("https://example.org"), plainDump)

    val marked: Xml.Element = process("See https://example.org[role=external] for more.\n")
    val markedDump: String = render(marked)
    val markedLinks: Seq[Xml.Element] = marked.gather(element =>
      Option.when(element.isElement(XmlElement.A) && element.getHref.contains("https://example.org"))(element)
    ).toSeq
    assert(markedLinks.size == 1, markedDump)
    assert(markedLinks.head.getClasses == Seq("external"), markedDump)
    assert(markedLinks.head.getText.contains("https://example.org"), markedDump)
  }

  test("|=== table survives cleanup without tableblock") {
    val xml: Xml.Element = process(
      """#|===
        #| A | B
        #
        #| 1 | 2
        #|===
        #""".stripMargin('#')
    )
    val dumped: String = render(xml)
    assert(dumped.contains("<table"), dumped)
    assert(!dumped.contains("tableblock"), dumped)
    val cells: Seq[String] = xml.gather( element =>
      Option.when(element.isElement(XmlElement.Th) || element.isElement(XmlElement.Td))(element.getText.trim)
    ).toSeq.filter(_.nonEmpty)
    assert(cells.contains("A"), dumped)
    assert(cells.contains("B"), dumped)
    assert(cells.contains("1"), dumped)
    assert(cells.contains("2"), dumped)
  }

  test("[source,scala] becomes language-scala") {
    val xml: Xml.Element = process(
      """[source,scala]
        |----
        |xs.map(f)
        |----
        |""".stripMargin
    )
    val dumped: String = render(xml)
    assert(dumped.contains("""class="language-scala""""), dumped)
    assert(dumped.contains("xs.map(f)"), dumped)
    val codes: Seq[Xml.Element] = xml.gather( element =>
      Option.when(element.isElement(XmlElement.Code))(element)
    ).toSeq
    assert(codes.exists(_.hasClass("language-scala")), dumped)
  }

  test("[.add]#When# is a span with data-apparatus") {
    val xml: Xml.Element = process("[.add]#When#\n")
    val dumped: String = render(xml)
    val spans: Seq[Xml.Element] = xml.gather(element =>
      Option.when(element.isElement(XmlElement.Span) && element.hasClass("add"))(element)
    ).toSeq
    assert(spans.size == 1, dumped)
    assert(spans.head.get("data-apparatus").contains("add"), dumped)
    val rendered: String = HtmlXmlWriterConfig.render(spans.head)
    assert(
      rendered.contains("""<span class="add" data-apparatus="add">""") ||
      rendered.contains("""<span data-apparatus="add" class="add">"""),
      rendered
    )
  }

  test("a bare highlight stays mark and is not apparatus") {
    val xml: Xml.Element = process("A #highlight# here.\n")
    val dumped: String = render(xml)
    assert(dumped.contains("<mark>"), dumped)
    assert(!dumped.contains("data-apparatus"), dumped)
    val marks: Seq[Xml.Element] = xml.gather(element =>
      Option.when(element.isElement(XmlElement.Mark))(element)
    ).toSeq
    assert(marks.exists(_.getText.contains("highlight")), dumped)
  }

  test("nested add and see spans are both apparatus") {
    val xml: Xml.Element = process("[.add]#before [.see]##inner## after#\n")
    val dumped: String = render(xml)
    val adds: Seq[Xml.Element] = xml.gather(element =>
      Option.when(element.isElement(XmlElement.Span) && element.get("data-apparatus").contains("add"))(element)
    ).toSeq
    assert(adds.size == 1, dumped)
    val inner: Seq[Xml.Element] = adds.head.gather(element =>
      Option.when(element.isElement(XmlElement.Span) && element.get("data-apparatus").contains("see"))(element)
    ).toSeq
    assert(inner.size == 1, dumped)
    assert(inner.head.getText.contains("inner"), dumped)
  }

  test("a block role is not apparatus") {
    val xml: Xml.Element = process(
      """[.add]
        |whole paragraph
        |""".stripMargin
    )
    val dumped: String = render(xml)
    assert(!dumped.contains("data-apparatus"), dumped)
    assert(dumped.contains("whole paragraph"), dumped)
  }

  test("[.add.see]#both# does not get data-apparatus") {
    val xml: Xml.Element = process("[.add.see]#both#\n")
    val dumped: String = render(xml)
    assert(!dumped.contains("data-apparatus"), dumped)
    assert(dumped.contains("both"), dumped)
  }

  test("include reads a sibling and a parent-directory file") {
    val dir: java.nio.file.Path = java.nio.file.Files.createTempDirectory("asciidoc-include")
    try
      val nested: java.nio.file.Path = dir.resolve("remarks")
      java.nio.file.Files.createDirectories(nested)
      java.nio.file.Files.writeString(dir.resolve("table.adoc"), "Generated table.\n")
      java.nio.file.Files.writeString(nested.resolve("sibling.adoc"), "Sibling chapter.\n")
      val source: String =
        """See the chapter.
          |
          |include::sibling.adoc[]
          |
          |include::../table.adoc[]
          |""".stripMargin
      val page: File = nested.resolve("page.adoc").toFile
      java.nio.file.Files.writeString(page.toPath, source)
      val xml: Xml.Element = AsciiDocMarkup.process(
        AsciiDocMarkup.parseOrThrow(source, page),
        PageErrorReporter.Silent
      ).body
      val dumped: String = render(xml)
      assert(dumped.contains("Sibling chapter."), dumped)
      assert(dumped.contains("Generated table."), dumped)
      assert(!dumped.contains("include::"), dumped)
    finally
      java.nio.file.Files.walk(dir).sorted(java.util.Comparator.reverseOrder()).forEach(java.nio.file.Files.delete)
  }
