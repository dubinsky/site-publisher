package org.podval.tools.publish.markup

import org.podval.xml.{HtmlXmlWriterConfig, Xml, XmlAttribute, XmlParser, XmlElement}
import org.scalatest.funsuite.AnyFunSuite
import java.io.File

final class MarkdownSpec extends AnyFunSuite:
  private def parse(input: String): Xml.Element =
    XmlParser.parseXml(MarkdownMarkup.xmlContent(input, File("t.md"))).toOption.get

  private def process(source: String): Xml.Element =
    MarkdownMarkup.process(parse(source), PageErrorReporter.Silent).body

  private def render(element: Xml.Element): String =
    HtmlXmlWriterConfig.render(element)

  private def harvest(xml: Xml.Element): (Map[String, Footnote], Xml.Element) =
    Footnote.harvest(xml)

  test("nested lists") {
    val xml: Xml.Element = parse(
      """* TOC
        |{:toc}
        |""".stripMargin
    )
    assert(xml.isElement(XmlElement.Div))
  }

  private def tocPlaceholders(xml: Xml.Element): Seq[Xml.Element] =
    xml.gather(el => Option.when(el.has(Toc.PlaceholderClass))(el)).toSeq

  test("Kramdown ul {:toc} becomes a TOC placeholder") {
    val xml: Xml.Element = process(
      """* TOC
        |{:toc}
        |
        |## Alpha
        |""".stripMargin
    )
    val dumped: String = render(xml)
    assert(tocPlaceholders(xml).size == 1, dumped)
    assert(!dumped.contains("{:toc}"), dumped)
  }

  test("Kramdown ol {:toc} becomes a TOC placeholder") {
    val xml: Xml.Element = process(
      """1. TOC
        |{:toc}
        |
        |## Alpha
        |""".stripMargin
    )
    assert(tocPlaceholders(xml).size == 1, render(xml))
  }

  test("[TOC] paragraph becomes a TOC placeholder") {
    val xml: Xml.Element = process(
      """[TOC]
        |
        |## Alpha
        |""".stripMargin
    )
    val dumped: String = render(xml)
    assert(tocPlaceholders(xml).size == 1, dumped)
    assert(!dumped.contains("[TOC]"), dumped)
  }

  test("[toc] is accepted case-insensitively") {
    val xml: Xml.Element = process("[toc]\n\n## Alpha\n")
    assert(tocPlaceholders(xml).size == 1, render(xml))
  }

  test("[TOC] is not a placeholder in a sentence, list, quote, code, or as a link") {
    def count(source: String): Int = tocPlaceholders(process(source)).size
    assert(count("See [TOC] here\n") == 0)
    assert(count("* [TOC]\n") == 0)
    assert(count("> [TOC]\n") == 0)
    assert(count("`[TOC]`\n") == 0)
    assert(count("[TOC]: /x\n\n[TOC]\n") == 0)
  }

  test("only the first top-level TOC placeholder is converted") {
    val xml: Xml.Element = process(
      """[TOC]
        |
        |## Alpha
        |
        |[TOC]
        |""".stripMargin
    )
    val dumped: String = render(xml)
    assert(tocPlaceholders(xml).size == 1, dumped)
    assert(dumped.contains("[TOC]"), dumped)
  }

  private def wikiBlocks(xml: Xml.Element): Seq[Xml.Element] =
    xml.gather(element => Option.when(WikiBlock.is(element))(element)).toSeq

  test("paragraph trailing ^id marks the paragraph") {
    val xml: Xml.Element = process("Intro ^blk\n")
    val found: Seq[Xml.Element] = wikiBlocks(xml)
    assert(found.size == 1, render(xml))
    assert(found.head.isElement(XmlElement.P), render(xml))
    assert(found.head.getId.contains("blk"), render(xml))
    assert(found.head.getText.contains("Intro"), render(xml))
    assert(!found.head.getText.contains("^blk"), render(xml))
  }

  test("standalone ^id after a list attaches to the list, not a leftover paragraph") {
    val xml: Xml.Element = process(
      """- a
        |- b
        |
        |^lst
        |""".stripMargin
    )
    val dumped: String = render(xml)
    val found: Seq[Xml.Element] = wikiBlocks(xml)
    assert(found.size == 1, dumped)
    assert(found.head.isElement(XmlElement.Ul) || found.head.isElement(XmlElement.Ol), dumped)
    assert(found.head.getId.contains("lst"), dumped)
    assert(!dumped.contains("^lst"), dumped)
  }

  test("list item trailing ^id marks the item, not the list") {
    val xml: Xml.Element = process(
      """- a
        |- b ^item
        |""".stripMargin
    )
    val dumped: String = render(xml)
    val found: Seq[Xml.Element] = wikiBlocks(xml)
    assert(found.size == 1, dumped)
    assert(found.head.isElement(XmlElement.Li), dumped)
    assert(found.head.getId.contains("item"), dumped)
    assert(found.head.getText.contains("b"), dumped)
  }

  test("a block id is letters, digits, and dashes") {
    def marked(source: String): Boolean = wikiBlocks(process(source)).nonEmpty
    assert(marked("Text ^good-id\n"))
    assert(!marked("Text ^bad.id\n"))
    assert(!marked("Text ^bad_id\n"))
    assert(!marked("Text^id\n"))
    val standalone: Xml.Element = process(
      """- a
        |- b
        |
        |^not an id!
        |""".stripMargin
    )
    assert(wikiBlocks(standalone).isEmpty, render(standalone))
  }

  test("Text ^[Note.] is a footnote, not a block id") {
    val xml: Xml.Element = process("Text ^[Note.]\n")
    val dumped: String = render(xml)
    assert(wikiBlocks(xml).isEmpty, dumped)
    assert(Footnote.linkIds(xml).size == 1, dumped)
    val (notes, _) = harvest(xml)
    val body: String = render(Xml.element(XmlElement.Span).setChildren(notes.values.head.nodes))
    assert(body.contains("Note."), body)
  }

  test("standalone ^id after a table, quote, or code fence attaches to that block") {
    def assertOn(source: String, name: String, id: String): Unit =
      val xml: Xml.Element = process(source)
      val dumped: String = render(xml)
      val found: Seq[Xml.Element] = wikiBlocks(xml)
      assert(found.exists(el => el.isNamed(name) && el.getId.contains(id)), dumped)
      assert(!dumped.contains(s"^$id"), dumped)
    assertOn(
      """| A | B |
         ||---|---|
         || 1 | 2 |
         |
         |^tbl
         |""".stripMargin,
      "table",
      "tbl"
    )
    assertOn(
      """> quoted
        |
        |^qt
        |""".stripMargin,
      "blockquote",
      "qt"
    )
    assertOn(
      """```scala
        |xs.map(f)
        |```
        |
        |^code
        |""".stripMargin,
      "pre",
      "code"
    )
  }

  test("See this [^note] becomes footnote IR; two uses share one body") {
    val xml: Xml.Element = process(
      """See this [^note] and again [^note].
        |
        |[^note]: A note.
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
    assert(Footnote.getCorrelationId(bodies.head) == ids.head, dumped)
    assert(dumped.contains("A note"), dumped)
    assert(!dumped.contains("""class="footnotes""""), dumped)
    val (notes, stripped) = harvest(xml)
    assert(notes.size == 1)
    val noteNodes: String = render(Xml.element(XmlElement.Span).setChildren(notes.values.head.nodes))
    assert(noteNodes.contains("A note"), noteNodes)
    assert(!noteNodes.contains("<p"), noteNodes)
    assert(!render(stripped).contains("""class="footnotes""""), render(stripped))
  }

  test("multi-paragraph FlexMark footnote unwraps each wrapping p") {
    val xml: Xml.Element = process(
      """See this [^note].
        |
        |[^note]: First paragraph.
        |
        |    Second paragraph.
        |""".stripMargin
    )
    val (notes, _) = harvest(xml)
    val noteNodes: String = render(Xml.element(XmlElement.Span).setChildren(notes.values.head.nodes))
    assert(noteNodes.contains("First paragraph"), noteNodes)
    assert(noteNodes.contains("Second paragraph"), noteNodes)
    assert(!noteNodes.contains("<p"), noteNodes)
  }

  test("inline ^[note] becomes footnote IR") {
    val xml: Xml.Element = process("See ^[A note.]\n")
    val dumped: String = render(xml)
    val ids: Seq[String] = Footnote.linkIds(xml).toSeq
    assert(ids.size == 1, dumped)
    val bodies: Seq[Xml.Element] = xml.gather(element =>
      Option.when(Footnote.isBody(element))(element)
    ).toSeq
    assert(bodies.size == 1, dumped)
    assert(Footnote.getCorrelationId(bodies.head) == ids.head, dumped)
    val (notes, _) = harvest(xml)
    val noteNodes: String = render(Xml.element(XmlElement.Span).setChildren(notes.values.head.nodes))
    assert(noteNodes.contains("A note."), noteNodes)
    assert(!noteNodes.contains("<p"), noteNodes)
  }

  test("two identical inline footnotes are two notes") {
    val xml: Xml.Element = process("See ^[same] and ^[same].\n")
    val dumped: String = render(xml)
    val ids: Seq[String] = Footnote.linkIds(xml).toSeq
    assert(ids.size == 2, dumped)
    assert(ids.toSet.size == 2, dumped)
    val (notes, _) = harvest(xml)
    assert(notes.size == 2, dumped)
    assert(notes.values.forall(note => render(Xml.element(XmlElement.Span).setChildren(note.nodes)).contains("same")))
  }

  test("inline footnotes number in source order with [^id]") {
    val xml: Xml.Element = process(
      """See [^a] then ^[inline] then [^b].
        |
        |[^a]: A.
        |
        |[^b]: B.
        |""".stripMargin
    )
    val dumped: String = render(xml)
    assert(Footnote.linkIds(xml).toSeq == Seq("1", "2", "3"), dumped)
    val (notes, _) = harvest(xml)
    def text(id: String): String = render(Xml.element(XmlElement.Span).setChildren(notes(id).nodes))
    assert(text("1").contains("A."), dumped)
    assert(text("2").contains("inline"), dumped)
    assert(text("3").contains("B."), dumped)
    val reversed: Xml.Element = process(
      """See ^[inline] then [^a].
        |
        |[^a]: A.
        |""".stripMargin
    )
    val reversedDump: String = render(reversed)
    assert(Footnote.linkIds(reversed).toSeq == Seq("1", "2"), reversedDump)
    val (reversedNotes, _) = harvest(reversed)
    assert(render(Xml.element(XmlElement.Span).setChildren(reversedNotes("1").nodes)).contains("inline"), reversedDump)
    assert(render(Xml.element(XmlElement.Span).setChildren(reversedNotes("2").nodes)).contains("A."), reversedDump)
  }

  test("an inline footnote works in a list, heading, quote, callout, and table cell") {
    def ids(source: String): Seq[String] = Footnote.linkIds(process(source)).toSeq
    assert(ids("- item ^[Note.]\n") == Seq("1"))
    val heading: Xml.Element = process("## Title ^[Note.]\n")
    val heads: Seq[Xml.Element] = heading.gather(el => Option.when(el.isElement(XmlElement.H2))(el)).toSeq
    assert(heads.size == 1, render(heading))
    assert(Footnote.linkIds(heads.head).toSeq == Seq("1"), render(heading))
    val titled: Markup.Processed = MarkdownMarkup.process(
      parse("# Title ^[Note.]\n"),
      PageErrorReporter.Silent
    )
    assert(titled.title.exists(title => Footnote.linkIds(title).toSeq == Seq("1")))
    assert(Footnote.linkIds(titled.body).isEmpty)
    val quote: Xml.Element = process("> quoted ^[Note.]\n")
    val quotes: Seq[Xml.Element] = quote.gather(el => Option.when(el.isElement(XmlElement.Blockquote))(el)).toSeq
    assert(quotes.size == 1, render(quote))
    assert(Footnote.linkIds(quotes.head).toSeq == Seq("1"), render(quote))
    val callout: Xml.Element = process(
      """> [!note] Title
        |> Body ^[Note.]
        |""".stripMargin
    )
    val callouts: Seq[Xml.Element] = callout.gather(el => Option.when(Admonition.is(el))(el)).toSeq
    assert(callouts.size == 1, render(callout))
    assert(Footnote.linkIds(callouts.head).toSeq == Seq("1"), render(callout))
    val table: Xml.Element = process(
      """| a ^[Note.] |
        || --- |
        || b |
        |""".stripMargin
    )
    val cells: Seq[Xml.Element] = table.gather(el =>
      Option.when(el.isElement(XmlElement.Td) || el.isElement(XmlElement.Th))(el)
    ).toSeq
    assert(cells.exists(cell => Footnote.linkIds(cell).nonEmpty), render(table))
  }

  test("an inline footnote inside a reference definition is a second note") {
    val xml: Xml.Element = process(
      """See [^id].
        |
        |[^id]: See ^[inner].
        |""".stripMargin
    )
    val dumped: String = render(xml)
    assert(Footnote.linkIds(xml).toSeq == Seq("1", "2"), dumped)
    val (notes, _) = harvest(xml)
    val outer: String = render(Xml.element(XmlElement.Span).setChildren(notes("1").nodes))
    assert(outer.contains("See"), outer)
    assert(Footnote.linkIds(notes("1").nodes).toSeq == Seq("2"), outer)
    assert(render(Xml.element(XmlElement.Span).setChildren(notes("2").nodes)).contains("inner"), dumped)
  }

  test("a two-line inline footnote is one note") {
    val xml: Xml.Element = process("See ^[first\nsecond].\n")
    val (notes, _) = harvest(xml)
    assert(notes.size == 1)
    val noteNodes: String = render(Xml.element(XmlElement.Span).setChildren(notes.values.head.nodes))
    assert(noteNodes.contains("first"), noteNodes)
    assert(noteNodes.contains("second"), noteNodes)
    assert(!noteNodes.contains("<p"), noteNodes)
  }

  test("a nested inline footnote finishes as a nested letter") {
    val xml: Xml.Element = process("See ^[outer ^[inner]].\n")
    val dumped: String = render(xml)
    val (notes, _) = harvest(xml)
    assert(notes.size == 2, dumped)
    val outerBody: String = render(Xml.element(XmlElement.Span).setChildren(notes("1").nodes))
    assert(Footnote.linkIds(notes("1").nodes).toSeq == Seq("2"), outerBody)
    val finished: Xml.Element = Footnote.finish(xml, PageErrorReporter.Silent)
    val finishedDump: String = render(finished)
    assert(finishedDump.contains("""id="_footnote_1""""), finishedDump)
    assert(finishedDump.contains("""id="_footnote_1_n_a""""), finishedDump)
    assert(finishedDump.contains("inner"), finishedDump)
  }

  test("a ] inside backticks does not close an inline footnote") {
    val xml: Xml.Element = process("See ^[before `]` after].\n")
    val dumped: String = render(xml)
    assert(Footnote.linkIds(xml).size == 1, dumped)
    val (notes, _) = harvest(xml)
    val noteNodes: String = render(Xml.element(XmlElement.Span).setChildren(notes.values.head.nodes))
    assert(noteNodes.contains("before"), noteNodes)
    assert(noteNodes.contains("after"), noteNodes)
    assert(noteNodes.contains("]"), noteNodes)
    val doubled: Xml.Element = process("See ^[``]`` still].\n")
    val (doubledNotes, _) = harvest(doubled)
    val doubledBody: String = render(Xml.element(XmlElement.Span).setChildren(doubledNotes.values.head.nodes))
    assert(doubledBody.contains("still"), render(doubled))
  }

  test("escaped \\^[x], a code span, and an unclosed note are not footnotes") {
    def none(source: String): Unit =
      val xml: Xml.Element = process(source)
      assert(Footnote.linkIds(xml).isEmpty, render(xml))
    none("See \\^[x] here.\n")
    none("See `^[x]` here.\n")
    none("See ^[no end\n")
    val escaped: String = render(process("See \\^[x] here.\n"))
    assert(escaped.contains("^[x]") || escaped.contains("^"), escaped)
    val code: Xml.Element = process("See `^[x]` here.\n")
    val codes: Seq[Xml.Element] = code.gather(el => Option.when(el.isElement(XmlElement.Code))(el)).toSeq
    assert(codes.exists(_.getText.contains("^[x]")), render(code))
  }

  test("a footnote inside link text stays link text") {
    val xml: Xml.Element = process("See [a ^[b]](https://example.com).\n")
    val dumped: String = render(xml)
    assert(Footnote.linkIds(xml).isEmpty, dumped)
    assert(dumped.contains("https://example.com"), dumped)
    assert(dumped.contains("^[b]"), dumped)
    val image: Xml.Element = process("![a ^[b]](pixel.svg)\n")
    val imageDump: String = render(image)
    assert(Footnote.linkIds(image).isEmpty, imageDump)
    assert(imgsAlt(image) == Seq("a ^b"), imageDump)
  }

  private def imgsAlt(xml: Xml.Element): Seq[String] =
    xml.gather(el => Option.when(el.isElement(XmlElement.Img))(el.get(XmlAttribute.Alt).getOrElse(""))).toSeq

  test("a pipe inside an inline note in a table cell stays in the note") {
    val xml: Xml.Element = process(
      """| a ^[b|c] |
        || --- |
        || d |
        |""".stripMargin
    )
    val dumped: String = render(xml)
    val cells: Seq[Xml.Element] = xml.gather(el =>
      Option.when(el.isElement(XmlElement.Td) || el.isElement(XmlElement.Th))(el)
    ).toSeq
    assert(cells.size == 2, dumped)
    assert(Footnote.linkIds(xml).toSeq == Seq("1"), dumped)
    val (notes, _) = harvest(xml)
    val body: String = render(Xml.element(XmlElement.Span).setChildren(notes("1").nodes))
    assert(body.contains("b|c"), body)
  }

  test("footnote after emphasis with no source space has no separating HTML space") {
    val xml: Xml.Element = process(
      """**this**[^note]
        |
        |[^note]: A note.
        |""".stripMargin
    )
    val (notes, harvested) = harvest(xml)
    val resolved: Xml.Element = harvested.transform(el =>
      Footnote.resolveLink(el, notes, notes, attachTip = true, PageErrorReporter.Silent)
    )
    val dumped: String = HtmlXmlWriterConfig.render(resolved, 40)
    val compact: String = dumped.replaceAll("\\s+", " ").replace("= ", "=")
    assert(compact.contains("""</strong><span class="footnote-ref""""), dumped)
    assert(!compact.contains("""</strong> <span class="footnote-ref""""), dumped)
  }

  test("| A | B | table survives convert") {
    val xml: Xml.Element = process(
      """#| A | B |
        #|---|---|
        #| 1 | 2 |
        #""".stripMargin('#')
    )
    val dumped: String = render(xml)
    assert(dumped.contains("<table"), dumped)
    val cells: Seq[String] = xml.gather( element =>
      Option.when(element.isElement(XmlElement.Th) || element.isElement(XmlElement.Td))(element.getText.trim)
    ).toSeq.filter(_.nonEmpty)
    assert(cells.contains("A"), dumped)
    assert(cells.contains("B"), dumped)
    assert(cells.contains("1"), dumped)
    assert(cells.contains("2"), dumped)
  }

  test("fenced ```scala becomes language-scala; inline `map` is code") {
    val xml: Xml.Element = process(
      """Use `map` in
        |
        |```scala
        |xs.map(f)
        |```
        |""".stripMargin
    )
    val dumped: String = render(xml)
    assert(dumped.contains("""class="language-scala""""), dumped)
    assert(dumped.contains("xs.map(f)"), dumped)
    val codes: Seq[Xml.Element] = xml.gather( element =>
      Option.when(element.isElement(XmlElement.Code))(element)
    ).toSeq
    val inline: Xml.Element = codes.find(c => !c.getClasses.exists(_.startsWith("language-"))).get
    assert(inline.getText.contains("map"), dumped)
    val pres: Seq[Xml.Element] = xml.gather( element =>
      Option.when(element.isElement(XmlElement.Pre))(element)
    ).toSeq
    assert(pres.size == 1, dumped)
    val preCode: Xml.Element = pres.head.childElements.find(_.isElement(XmlElement.Code)).get
    assert(preCode.hasClass("language-scala"), dumped)
    assert(preCode.getText.contains("xs.map(f)"), dumped)
  }

  private def marks(xml: Xml.Element): Seq[Xml.Element] =
    xml.gather(element => Option.when(element.isElement(XmlElement.Mark))(element)).toSeq

  test("==text== publishes as mark") {
    val xml: Xml.Element = process("==remember this==\n")
    val dumped: String = render(xml)
    val found: Seq[Xml.Element] = marks(xml)
    assert(found.size == 1, dumped)
    assert(found.head.getClasses.isEmpty, dumped)
    assert(found.head.getText == "remember this", dumped)
    assert(render(found.head).contains("<mark>"), dumped)
  }

  test("a leading color emoji selects the mark class and is not published") {
    val colors: Seq[(String, String)] = Seq(
      ("🔴", "mark-red"),
      ("🟠", "mark-orange"),
      ("🟡", "mark-yellow"),
      ("🟢", "mark-green"),
      ("🔵", "mark-blue"),
      ("🟣", "mark-purple")
    )
    colors.foreach: (emoji, css) =>
      val xml: Xml.Element = process(s"==${emoji}Important==\n")
      val dumped: String = render(xml)
      val found: Seq[Xml.Element] = marks(xml)
      assert(found.size == 1, dumped)
      assert(found.head.hasClass(css), dumped)
      assert(found.head.getText == "Important", dumped)
      assert(!found.head.getText.contains(emoji), dumped)
      assert(!xml.getText.contains(emoji), dumped)
  }

  test("a color emoji before strong is the mark class and the emoji is absent") {
    val xml: Xml.Element = process("==🔴**Important**==\n")
    val dumped: String = render(xml)
    val found: Seq[Xml.Element] = marks(xml)
    assert(found.size == 1, dumped)
    assert(found.head.hasClass("mark-red"), dumped)
    val strong: Option[Xml.Element] = found.head.childElements.find(_.isElement(XmlElement.Strong))
    assert(strong.exists(_.getText == "Important"), dumped)
    assert(render(found.head).contains("<strong>Important</strong>"), dumped)
    assert(!found.head.getText.contains("🔴"), dumped)
    assert(!xml.getText.contains("🔴"), dumped)
  }

  test("an emoji inside strong stays in a default mark") {
    val xml: Xml.Element = process("==**🔴Important**==\n")
    val dumped: String = render(xml)
    val found: Seq[Xml.Element] = marks(xml)
    assert(found.size == 1, dumped)
    assert(found.head.getClasses.isEmpty, dumped)
    val strong: Option[Xml.Element] = found.head.childElements.find(_.isElement(XmlElement.Strong))
    assert(strong.exists(_.getText.contains("🔴")), dumped)
    assert(strong.exists(_.getText.contains("Important")), dumped)
  }

  test("only the first color emoji is the class") {
    val xml: Xml.Element = process("==🔴🟠text==\n")
    val dumped: String = render(xml)
    val found: Seq[Xml.Element] = marks(xml)
    assert(found.size == 1, dumped)
    assert(found.head.hasClass("mark-red"), dumped)
    assert(found.head.getText == "🟠text", dumped)
    assert(!found.head.getText.contains("🔴"), dumped)
    assert(!xml.getText.contains("🔴"), dumped)
  }

  test("a space after the color emoji is kept") {
    val xml: Xml.Element = process("==🔴 Important==\n")
    val dumped: String = render(xml)
    val found: Seq[Xml.Element] = marks(xml)
    assert(found.size == 1, dumped)
    assert(found.head.hasClass("mark-red"), dumped)
    assert(found.head.getText == " Important", dumped)
    assert(!xml.getText.contains("🔴"), dumped)
  }

  test("an unsupported emoji stays inside a default mark") {
    val xml: Xml.Element = process("==⭐text==\n")
    val dumped: String = render(xml)
    val found: Seq[Xml.Element] = marks(xml)
    assert(found.size == 1, dumped)
    assert(found.head.getClasses.isEmpty, dumped)
    assert(found.head.getText == "⭐text", dumped)
  }

  test("equals runs that are not exactly two on each side stay literal") {
    List("=text=", "===text===", "==text===", "===text==", "== text==").foreach: source =>
      val xml: Xml.Element = process(source + "\n")
      val dumped: String = render(xml)
      assert(marks(xml).isEmpty, dumped)
      assert(xml.getText.contains(source), dumped)
  }

  test("a highlight can contain a wiki link and a split alias does not") {
    val linked: Xml.Element = process("==[[Note]]==\n")
    val linkedDump: String = render(linked)
    val found: Seq[Xml.Element] = marks(linked)
    assert(found.size == 1, linkedDump)
    val anchors: Seq[Xml.Element] = found.head.gather(element =>
      Option.when(element.isA && element.hasClass("wiki-link"))(element)
    ).toSeq
    assert(anchors.size == 1, linkedDump)
    assert(anchors.head.get("data-wiki-ref").contains("Note"), linkedDump)
    assert(linkedDump.contains("""class="wiki-link""""), linkedDump)
    assert(linkedDump.contains("""data-wiki-ref="Note""""), linkedDump)

    val split: Xml.Element = process("[[Note|==hi==]]\n")
    val splitDump: String = render(split)
    val pieces: Seq[Xml.Element] = marks(split)
    assert(pieces.size == 1, splitDump)
    assert(pieces.head.getText == "hi", splitDump)
    assert(split.gather(element => Option.when(element.hasClass("wiki-link"))(element)).isEmpty, splitDump)
    assert(!splitDump.contains("wiki-link"), splitDump)
    assert(split.getText.contains("[[Note|"), splitDump)
    assert(split.getText.contains("]]"), splitDump)
  }

  test("equals signs in a code span or a fence stay code") {
    val inline: Xml.Element = process("See `==` here.\n")
    val inlineDump: String = render(inline)
    assert(marks(inline).isEmpty, inlineDump)
    val codes: Seq[Xml.Element] = inline.gather(element =>
      Option.when(element.isElement(XmlElement.Code))(element)
    ).toSeq
    assert(codes.exists(_.getText.contains("==")), inlineDump)

    val fenced: Xml.Element = process(
      """```
        |==text==
        |```
        |""".stripMargin
    )
    val fencedDump: String = render(fenced)
    assert(marks(fenced).isEmpty, fencedDump)
    val pres: Seq[Xml.Element] = fenced.gather(element =>
      Option.when(element.isElement(XmlElement.Pre))(element)
    ).toSeq
    assert(pres.size == 1, fencedDump)
    assert(pres.head.getText.contains("==text=="), fencedDump)
  }

  test("an escaped equals sign publishes as equals signs") {
    val xml: Xml.Element = process("See \\== here.\n")
    val dumped: String = render(xml)
    assert(marks(xml).isEmpty, dumped)
    assert(xml.getText.contains("=="), dumped)
    assert(!xml.getText.contains("\\"), dumped)
  }

  test("authored HTML mark.line-through becomes del and mark-red stays mark") {
    val struck: Xml.Element = process("See <mark class=\"line-through\">gone</mark>.\n")
    val struckDump: String = render(struck)
    assert(marks(struck).isEmpty, struckDump)
    val dels: Seq[Xml.Element] = struck.gather(element =>
      Option.when(element.isElement(XmlElement.Del))(element)
    ).toSeq
    assert(dels.size == 1, struckDump)
    assert(dels.head.getText.contains("gone"), struckDump)
    assert(!struckDump.contains("line-through"), struckDump)

    val kept: Xml.Element = process("See <mark class=\"mark-red\">kept</mark>.\n")
    val keptDump: String = render(kept)
    val found: Seq[Xml.Element] = marks(kept)
    assert(found.size == 1, keptDump)
    assert(found.head.hasClass("mark-red"), keptDump)
    assert(found.head.getText.contains("kept"), keptDump)
    assert(kept.gather(element => Option.when(Strike.is(element))(element)).isEmpty, keptDump)
  }
