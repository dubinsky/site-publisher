package org.podval.tools.publish.markup

import de.undercouch.citeproc.bibtex.{BibTeXConverter, BibTeXItemDataProvider}
import org.podval.xml.{HtmlXmlWriterConfig, Xml, XmlParser, XmlElement}
import org.scalatest.funsuite.AnyFunSuite
import zio.blocks.chunk.Chunk
import java.io.{ByteArrayInputStream, File}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class CitationSpec extends AnyFunSuite:
  private val knuthLamportBib: String =
    """@book{knuth79,
      |  author = {Knuth, Donald E.},
      |  title = {TeX and Metafont},
      |  year = {1979},
      |  publisher = {Digital Press}
      |}
      |@article{lamport94,
      |  author = {Lamport, Leslie},
      |  title = {LaTeX},
      |  year = {1994},
      |  journal = {Somewhere}
      |}
      |""".stripMargin

  private def bibliography(style: String, bib: String = knuthLamportBib): Bibliography =
    val provider: BibTeXItemDataProvider = BibTeXItemDataProvider()
    provider.addDatabase(BibTeXConverter().loadDatabase(
      ByteArrayInputStream(bib.getBytes(StandardCharsets.UTF_8))
    ))
    Bibliography(Some(provider), style, "en-US")

  private def render(element: Xml.Element): String = HtmlXmlWriterConfig.render(element)

  private def parse(xml: String): Xml.Element = XmlParser.parseXmlOrThrow(xml)

  private final class RecordingReporter extends PageErrorReporter:
    var errors: Seq[(PageErrorKind, String)] = Seq.empty
    override def error(
      kind: PageErrorKind,
      message: String,
      cause: Option[Throwable] = None
    ): Unit =
      errors = errors :+ (kind -> message)

  private def cites(xml: Xml.Element): Seq[Xml.Element] =
    Citation.gather(xml).toSeq

  private def citeItems(xml: Xml.Element): Seq[(Citation.Mode, Citation.Item)] =
    cites(xml).flatMap: c =>
      Citation.modeOf(c) match
        case Right(mode) => Citation.itemsOf(c).map(mode -> _)
        case Left(_) => Seq.empty

  private def wrap(nodes: Xml.Node*): Xml.Element =
    Xml.element(XmlElement.Div).setChildren(Chunk.from(nodes))

  private def withTempDir(body: File => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-bib")
    try body(path.toFile)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))

  test("parseAsciiDocList keeps a key list and treats a locator word as a locator") {
    val one: Seq[Citation.Item] = Citation.parseAsciiDocList("knuth79")
    assert(one.map(_.key) == Seq("knuth79"))
    assert(one.head.locator.isEmpty)
    val located: Seq[Citation.Item] = Citation.parseAsciiDocList("knuth79, p. 12")
    assert(located.map(_.key) == Seq("knuth79"))
    assert(located.head.locator.contains("p. 12"))
    val compact: Seq[Citation.Item] = Citation.parseAsciiDocList("knuth79, p.12")
    assert(compact.map(_.key) == Seq("knuth79"))
    assert(compact.head.locator.contains("p.12"))
    val two: Seq[Citation.Item] = Citation.parseAsciiDocList("knuth79, lamport94")
    assert(two.map(_.key) == Seq("knuth79", "lamport94"))
    assert(two.forall(_.locator.isEmpty))
    val preface: Seq[Citation.Item] = Citation.parseAsciiDocList("smith, preface")
    assert(preface.map(_.key) == Seq("smith"))
    assert(preface.head.locator.contains("preface"))
    val titled: Seq[Citation.Item] = Citation.parseAsciiDocList("smith, Preface")
    assert(titled.map(_.key) == Seq("smith"))
    assert(titled.head.locator.contains("Preface"))
    val dotted: Seq[Citation.Item] = Citation.parseAsciiDocList("knuth.79, lamport/94")
    assert(dotted.map(_.key) == Seq("knuth.79", "lamport/94"))
    val plus: Seq[Citation.Item] = Citation.parseAsciiDocList("smith+jones")
    assert(plus.map(_.key) == Seq("smith+jones"))
    val invalidFirst: Seq[Citation.Item] = Citation.parseAsciiDocList("123abc, knuth79")
    assert(invalidFirst.isEmpty)
    assert(Citation.isBibKey("knuth.79"))
    assert(Citation.isBibKey("lamport/94"))
    assert(Citation.isBibKey("smith+jones"))
    assert(!Citation.isBibKey("123abc"))
  }

  test("CiteMacro.raw joins target and all positional attributes") {
    val attrs = new java.util.HashMap[String, Object]()
    attrs.put("1", "knuth79")
    attrs.put("2", "lamport94")
    assert(CiteMacro.raw("", attrs) == "knuth79, lamport94")
    attrs.clear()
    attrs.put("1", "p. 12")
    assert(CiteMacro.raw("knuth79", attrs) == "knuth79, p. 12")
    attrs.clear()
    attrs.put("1", "knuth79")
    attrs.put("2", "p. 12")
    assert(CiteMacro.raw("", attrs) == "knuth79, p. 12")
  }

  test("AsciiDoc cite:[key] and bibliography::[] become IR stubs") {
    val xml: Xml.Element = AsciiDocMarkup.parseOrThrow(
      """See cite:[knuth79] and citenp:[lamport94] and cite:knuth79[p. 12].
        |
        |cite:[knuth79, p. 12] and cite:[knuth79, lamport94] and citenp:lamport94[].
        |
        |cite:[smith, preface]
        |
        |bibliography::[]
        |""".stripMargin,
      File("t.adoc").getAbsoluteFile
    )
    val cleaned: Xml.Element = AsciiDocMarkup.cleanup(xml)
    val items: Seq[(Citation.Mode, Citation.Item)] = citeItems(cleaned)
    val dumped: String = render(cleaned)
    assert(items.exists((mode, item) => mode == Citation.Mode.Parenthetical && item.key == "knuth79" && item.locator.isEmpty), dumped)
    assert(items.exists((mode, item) => mode == Citation.Mode.Narrative && item.key == "lamport94"), dumped)
    assert(items.exists((mode, item) => mode == Citation.Mode.Parenthetical && item.key == "knuth79" && item.locator.contains("p. 12")), dumped)
    assert(items.exists((_, item) => item.key == "knuth79") && items.exists((_, item) => item.key == "lamport94"), dumped)
    val multi: Option[Xml.Element] = cites(cleaned).find(c => Citation.itemsOf(c).map(_.key) == Seq("knuth79", "lamport94"))
    assert(multi.isDefined, dumped)
    val preface: Option[Xml.Element] =
      cites(cleaned).find(c => Citation.itemsOf(c).map(_.key) == Seq("smith"))
    assert(preface.isDefined, dumped)
    assert(Citation.itemsOf(preface.get).head.locator.contains("preface"), dumped)
    assert(!cites(cleaned).exists(c => Citation.itemsOf(c).exists(_.key == "preface")), dumped)
    assert(dumped.contains("""class="bibliography""""), dumped)
  }

  test("AsciiDoc cite can be escaped and a locator may contain ]") {
    val xml: Xml.Element = AsciiDocMarkup.parseOrThrow(
      """See \cite:[knuth79] and cite:smith[p. 3\]].
        |""".stripMargin,
      File("t.adoc").getAbsoluteFile
    )
    val cleaned: Xml.Element = AsciiDocMarkup.cleanup(xml)
    val dumped: String = render(cleaned)
    assert(dumped.contains("cite:[knuth79]"), dumped)
    assert(!citeItems(cleaned).exists((_, item) => item.key == "knuth79"), dumped)
    val smith: Option[Xml.Element] =
      cites(cleaned).find(c => Citation.itemsOf(c).map(_.key) == Seq("smith"))
    assert(smith.isDefined, dumped)
    assert(Citation.itemsOf(smith.get).head.locator.contains("p. 3]"), dumped)
  }

  test("AsciiDoc cleanup keeps bibliography div") {
    val xml: Xml.Element = parse("""<div><div class="bibliography"></div></div>""")
    val cleaned: String = render(AsciiDocMarkup.cleanup(xml))
    assert(cleaned.contains("""class="bibliography""""))
  }

  test("AsciiDoc [bibliography] [[[id]]] and <<id>> become native items, not citeproc stubs") {
    val xml: Xml.Element = AsciiDocMarkup.parseOrThrow(
      """See <<knuth-book>> and <<lamport94>> and cite:[knuth79].
        |
        |[bibliography]
        |* [[[knuth-book]]] Knuth, Donald E. _The Art of Computer Programming_. 1968.
        |* [[[lamport94,Lamport 94]]] Lamport. _LaTeX_. 1994.
        |
        |bibliography::[]
        |""".stripMargin,
      File("t.adoc").getAbsoluteFile
    )
    val cleaned: Xml.Element = AsciiDocMarkup.cleanup(xml)
    val dumped: String = render(cleaned)
    val items: Seq[Xml.Element] =
      cleaned.gather(el => Option.when(BibliographyItem.isItem(el))(el)).toSeq
    assert(items.map(_.getId).toSet == Set(Some("knuth-book"), Some("lamport94")), dumped)
    assert(cleaned.gather(el => Option.when(BibliographyItem.isList(el))(el)).nonEmpty, dumped)
    assert(dumped.contains("""href="#knuth-book""""), dumped)
    assert(dumped.contains("""href="#lamport94""""), dumped)
    assert(dumped.contains("Lamport 94"), dumped)
    assert(!dumped.contains("""<a id="knuth-book""""), dumped)
    val stubs: Seq[(Citation.Mode, Citation.Item)] = citeItems(cleaned)
    assert(stubs.exists((_, item) => item.key == "knuth79"), dumped)
    assert(!stubs.exists((_, item) => item.key == "knuth-book"), dumped)
    val placeholders: Seq[Xml.Element] =
      cleaned.gather(el => Option.when(Citation.isPlaceholder(el))(el)).toSeq
    assert(placeholders.size == 1, dumped)
    val defs: Map[String, Xml.Nodes] = BibliographyItem.definitions(cleaned)
    assert(defs.keySet == Set("knuth-book", "lamport94"), dumped)
    assert(Xml.toString(defs("knuth-book")).contains("Knuth"), dumped)
  }

  test("resolve fills citeproc placeholder and leaves a native bibliography list") {
    val bib: Bibliography = bibliography("apa")
    val stub: Xml.Element = Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item("knuth79")))
    val nativeItem: Xml.Element =
      Xml.element(XmlElement.Li).add(BibliographyItem.ItemClass).setId("knuth-book").setText("Knuth book")
    val nativeList: Xml.Element =
      Xml.element(XmlElement.Ul).add(Citation.ListClass).setChildren(Chunk(nativeItem))
    val xml: Xml.Element = wrap(
      Xml.element(XmlElement.P).setChildren(Chunk(stub)),
      nativeList,
      Citation.listPlaceholder
    )
    val (resolved, labels) = bib.resolve(xml)
    val dumped: String = render(resolved)
    assert(labels.isEmpty, labels)
    val native: Seq[Xml.Element] =
      resolved.gather(el => Option.when(BibliographyItem.isList(el))(el)).toSeq
    assert(native.size == 1, dumped)
    assert(native.head.childElements.exists(_.getId.contains("knuth-book")), dumped)
    val generated: Seq[Xml.Element] =
      resolved.gather(el => Option.when(Citation.isList(el))(el)).toSeq
    assert(generated.size == 1, dumped)
    assert(dumped.contains(s"""id="${Citation.entryId("knuth79")}""""), dumped)
    assert(dumped.contains("""id="knuth-book""""), dumped)
    assert(dumped.contains(s"""href="${Citation.entryHref("knuth79")}""""), dumped)
  }

  test("Markdown [@key], locator, narrative @key; email left alone") {
    val xml: Xml.Element = MarkdownMarkup.parseOrThrow(
      """See [@knuth79] and [@knuth79, p. 12] and @lamport94.
        |
        |Email me@host.com please.
        |
        |:::bibliography
        |""".stripMargin,
      File("t.md")
    )
    val converted: Xml.Element = MarkdownCite.convertElement(xml)
    val items: Seq[(Citation.Mode, Citation.Item)] = citeItems(converted)
    val dumped: String = render(converted)
    assert(items.exists((_, item) => item.key == "knuth79" && item.locator.isEmpty), dumped)
    assert(items.exists((_, item) => item.key == "knuth79" && item.locator.contains("p. 12")), dumped)
    assert(items.exists((mode, item) => mode == Citation.Mode.Narrative && item.key == "lamport94"), dumped)
    assert(dumped.contains("me@host.com"), dumped)
    assert(dumped.contains("""class="bibliography""""), dumped)
  }

  test("bracket cite accepts a dotted BibTeX key") {
    val xml: Xml.Element = MarkdownMarkup.parseOrThrow(
      "See [@knuth.79].",
      File("t.md")
    )
    val converted: Xml.Element = MarkdownCite.convertElement(xml)
    val items: Seq[(Citation.Mode, Citation.Item)] = citeItems(converted)
    val dumped: String = render(converted)
    assert(items.exists((_, item) => item.key == "knuth.79"), dumped)
  }

  test("narrative @foo.bar stops at the dot") {
    val xml: Xml.Element = MarkdownMarkup.parseOrThrow(
      "See @foo.bar later.",
      File("t.md")
    )
    val converted: Xml.Element = MarkdownCite.convertElement(xml)
    val items: Seq[(Citation.Mode, Citation.Item)] = citeItems(converted)
    val dumped: String = render(converted)
    assert(items.exists((mode, item) => mode == Citation.Mode.Narrative && item.key == "foo"), dumped)
    assert(!items.exists((_, item) => item.key.contains('.')), dumped)
    assert(converted.getText.contains(".bar"), dumped)
  }

  test("Markdown @key inside code and a fenced block stays literal") {
    val xml: Xml.Element = MarkdownMarkup.parseOrThrow(
      """See `@hand` and @lamport94.
        |
        |```
        |every @facs resolves
        |```
        |""".stripMargin,
      File("t.md")
    )
    val converted: Xml.Element = MarkdownCite.convertElement(xml)
    val items: Seq[(Citation.Mode, Citation.Item)] = citeItems(converted)
    val dumped: String = render(converted)
    assert(dumped.contains("@hand"), dumped)
    assert(dumped.contains("@facs"), dumped)
    assert(!dumped.contains("data-key=\"hand\""), dumped)
    assert(!dumped.contains("data-key=\"facs\""), dumped)
    assert(items.exists((mode, item) => mode == Citation.Mode.Narrative && item.key == "lamport94"), dumped)
    assert(!items.exists((_, item) => item.key == "hand" || item.key == "facs"), dumped)
  }

  test("Markdown \\@handle stays literal") {
    val xml: Xml.Element = MarkdownMarkup.parseOrThrow(
      """See \@handle and @lamport94.
        |""".stripMargin,
      File("t.md")
    )
    val converted: Xml.Element = MarkdownCite.convertElement(xml)
    val items: Seq[(Citation.Mode, Citation.Item)] = citeItems(converted)
    val dumped: String = render(converted)
    assert(dumped.contains("@handle"), dumped)
    assert(!dumped.contains("\uE000"), dumped)
    assert(!items.exists((_, item) => item.key == "handle"), dumped)
    assert(items.exists((mode, item) => mode == Citation.Mode.Narrative && item.key == "lamport94"), dumped)
  }

  test("Markdown [-@key] and [@key1; @key2]") {
    val xml: Xml.Element = MarkdownMarkup.parseOrThrow(
      "See [-@knuth79] and [@knuth79; @lamport94].",
      File("t.md")
    )
    val converted: Xml.Element = MarkdownCite.convertElement(xml)
    val items: Seq[(Citation.Mode, Citation.Item)] = citeItems(converted)
    val dumped: String = render(converted)
    assert(items.exists((mode, item) => mode == Citation.Mode.SuppressAuthor && item.key == "knuth79"), dumped)
    val multi: Option[Xml.Element] =
      cites(converted).find(c => Citation.itemsOf(c).map(_.key) == Seq("knuth79", "lamport94"))
    assert(multi.isDefined, dumped)
    assert(Citation.modeOf(multi.get) == Right(Citation.Mode.Parenthetical))
  }

  test("DocBook citation and empty bibliography become citeproc stubs") {
    val xml: Xml.Element = DocBookMarkup.process(
      parse(
        """<article>
          |<para>See <citation>knuth79</citation> and <citation>knuth79, p. 12</citation>
          |and <biblioref linkend="lamport94"/>.</para>
          |<bibliography/>
          |</article>""".stripMargin
      ),
      PageErrorReporter.Silent
    ).body
    val items: Seq[(Citation.Mode, Citation.Item)] = citeItems(xml)
    val dumped: String = render(xml)
    assert(items.exists((_, item) => item.key == "knuth79" && item.locator.isEmpty), dumped)
    assert(items.exists((_, item) => item.key == "knuth79" && item.locator.contains("p. 12")), dumped)
    assert(items.exists((_, item) => item.key == "lamport94" && item.locator.isEmpty), dumped)
    assert(xml.gather(el => Option.when(Citation.isPlaceholder(el))(el)).size == 1, dumped)
    assert(!dumped.contains("db-class"), dumped)
  }

  test("DocBook biblioref locator comes from begin, end, and units, not xrefstyle") {
    val xml: Xml.Element = DocBookMarkup.process(
      parse(
        """<article>
          |<para>See <biblioref linkend="knuth79" begin="12" units="page" xrefstyle="select: label"/>
          |and <biblioref linkend="lamport94" begin="3" end="5"/>
          |and <biblioref linkend="other">p. 9</biblioref>.</para>
          |<bibliography/>
          |</article>""".stripMargin
      ),
      PageErrorReporter.Silent
    ).body
    val items: Seq[(Citation.Mode, Citation.Item)] = citeItems(xml)
    val dumped: String = render(xml)
    assert(items.exists((_, item) => item.key == "knuth79" && item.locator.contains("page 12")), dumped)
    assert(items.exists((_, item) => item.key == "lamport94" && item.locator.contains("3–5")), dumped)
    assert(items.exists((_, item) => item.key == "other" && item.locator.contains("p. 9")), dumped)
    assert(!items.exists((_, item) => item.locator.exists(_.contains("select"))), dumped)
  }

  test("DocBook bibliography entries are native items, not citeproc stubs") {
    val xml: Xml.Element = DocBookMarkup.process(
      parse(
        """<article>
          |<para>See <link linkend="knuth79">Knuth 1979</link>
          |and <biblioref linkend="lamport94"/>.</para>
          |<bibliography>
          |  <biblioentry xml:id="knuth79">Knuth, Donald E.</biblioentry>
          |  <bibliomixed xml:id="lamport94">Lamport, Leslie. LaTeX. 1994.</bibliomixed>
          |</bibliography>
          |</article>""".stripMargin
      ),
      PageErrorReporter.Silent
    ).body
    val dumped: String = render(xml)
    val items: Seq[Xml.Element] =
      xml.gather(el => Option.when(BibliographyItem.isItem(el))(el)).toSeq
    assert(items.map(_.getId).toSet == Set(Some("knuth79"), Some("lamport94")), dumped)
    assert(xml.gather(el => Option.when(BibliographyItem.isList(el))(el)).nonEmpty, dumped)
    assert(dumped.contains("""href="#knuth79""""), dumped)
    assert(citeItems(xml).isEmpty, dumped)
  }

  test("MarkdownMarkup.process converts Pandoc cites") {
    val xml: Xml.Element = MarkdownMarkup.parseOrThrow(
      "See [@knuth79] and [-@lamport94].",
      File("t.md")
    )
    val processed: Xml.Element = MarkdownMarkup.process(xml, PageErrorReporter.Silent).body
    val items: Seq[(Citation.Mode, Citation.Item)] = citeItems(processed)
    val dumped: String = render(processed)
    assert(items.exists((mode, item) => mode == Citation.Mode.Parenthetical && item.key == "knuth79"), dumped)
    assert(items.exists((mode, item) => mode == Citation.Mode.SuppressAuthor && item.key == "lamport94"), dumped)
  }

  test("resolve APA in-text and cited-only list; unknown key is unresolved") {
    val bib: Bibliography = bibliography("apa")
    val stub: Xml.Element = Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item("knuth79")))
    val unknown: Xml.Element = Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item("missing")))
    val (replacements, list) = bib.format(Seq(stub, unknown))
    val knownHtml: String = render(replacements(stub))
    val unknownHtml: String = render(replacements(unknown))
    assert(knownHtml.toLowerCase.contains("knuth"), knownHtml)
    assert(knownHtml.contains(s"""href="${Citation.entryHref("knuth79")}""""), knownHtml)
    assert(unknownHtml.contains("unresolved-citation"), unknownHtml)
    assert(!unknownHtml.contains("href="), unknownHtml)
    val listHtml: String = render(list.get)
    assert(listHtml.toLowerCase.contains("knuth"), listHtml)
    assert(!listHtml.toLowerCase.contains("lamport"), listHtml)
    assert(listHtml.contains(s"""id="${Citation.entryId("knuth79")}""""), listHtml)
  }

  test("APA same author and year keeps each citation on its own stub") {
    val smithBib: String =
      """@book{smith2020a,
        |  author = {Smith, John},
        |  title = {Alpha},
        |  year = {2020},
        |  publisher = {One Press}
        |}
        |@book{smith2020z,
        |  author = {Smith, John},
        |  title = {Zulu},
        |  year = {2020},
        |  publisher = {Two Press}
        |}
        |""".stripMargin
    // Zulu is cited first. Alpha sorts before it, so citeproc renumbers Zulu and, because
    // the author-year text does not change, returns the new citation at index 0.
    // .get(0) would still show Smith on the second stub; writing that index onto the first
    // stub drops the second. Both stubs have to keep their own key.
    val zulu: Xml.Element =
      Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item("smith2020z")))
    val alpha: Xml.Element =
      Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item("smith2020a")))
    val alone: Bibliography = bibliography("apa", smithBib)
    val aloneHtml: String = render(alone.format(Seq(zulu))._1(zulu))
    val (replacements, _) = bibliography("apa", smithBib).format(Seq(zulu, alpha))
    val zuluHtml: String = render(replacements(zulu))
    val alphaHtml: String = render(replacements(alpha))
    assert(aloneHtml.contains("Smith") && aloneHtml.contains("2020"), aloneHtml)
    assert(zuluHtml.contains("Smith") && zuluHtml.contains("2020"), zuluHtml)
    assert(alphaHtml.contains("Smith") && alphaHtml.contains("2020"), alphaHtml)
    assert(zuluHtml.contains(Citation.entryHref("smith2020z")), zuluHtml)
    assert(alphaHtml.contains(Citation.entryHref("smith2020a")), alphaHtml)
    assert(!alphaHtml.contains(Citation.entryHref("smith2020z")), alphaHtml)
    // citeproc-java 3.5.3 does not add a year suffix, so the first citation stays as it was alone.
    // A style that does change the earlier text is locked below; .get(0) fails that one.
    assert(zuluHtml == aloneHtml, zuluHtml)
  }

  test("a later cite that renumbers an earlier one updates that stub, not the new stub") {
    // Author order is Knuth then Lamport. Citing Lamport first makes it [1]; citing Knuth
    // next sorts Knuth first, so Lamport becomes [2] and Knuth is [1]. .get(0) writes [2]
    // onto Knuth and leaves Lamport as [1].
    val lamport: Xml.Element =
      Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item("lamport94")))
    val knuth: Xml.Element =
      Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item("knuth79")))
    val aloneHtml: String = render(bibliography("nlm-citation-name").format(Seq(lamport))._1(lamport))
    val (replacements, _) = bibliography("nlm-citation-name").format(Seq(lamport, knuth))
    val lamportHtml: String = render(replacements(lamport))
    val knuthHtml: String = render(replacements(knuth))
    assert(aloneHtml.contains("(1)"), aloneHtml)
    assert(lamportHtml != aloneHtml, lamportHtml)
    assert(lamportHtml.contains("(2)"), lamportHtml)
    assert(knuthHtml.contains("(1)"), knuthHtml)
    assert(knuthHtml != lamportHtml, knuthHtml)
    assert(lamportHtml.contains(Citation.entryHref("lamport94")), lamportHtml)
    assert(knuthHtml.contains(Citation.entryHref("knuth79")), knuthHtml)
  }

  test("IEEE numbers citations in document order") {
    val bib: Bibliography = bibliography("ieee")
    val first: Xml.Element = Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item("knuth79")))
    val second: Xml.Element = Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item("lamport94")))
    val (replacements, _) = bib.format(Seq(first, second))
    assert(render(replacements(first)).contains("[1]"), render(replacements(first)))
    assert(render(replacements(first)).contains(s"""href="${Citation.entryHref("knuth79")}""""), render(replacements(first)))
    assert(render(replacements(second)).contains("[2]"), render(replacements(second)))
    assert(render(replacements(second)).contains(s"""href="${Citation.entryHref("lamport94")}""""), render(replacements(second)))
  }

  test("APA locator, narrative, and suppress-author") {
    val bib: Bibliography = bibliography("apa")
    val located: Xml.Element =
      Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item("knuth79", Some("p. 12"))))
    val narrative: Xml.Element =
      Citation.cite(Citation.Mode.Narrative, Seq(Citation.Item("knuth79")))
    val suppress: Xml.Element =
      Citation.cite(Citation.Mode.SuppressAuthor, Seq(Citation.Item("knuth79")))
    val parenthetical: Xml.Element =
      Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item("knuth79")))
    val (replacements, _) = bib.format(Seq(located, narrative, suppress, parenthetical))
    val locatedHtml: String = render(replacements(located))
    val narrativeHtml: String = render(replacements(narrative))
    val suppressHtml: String = render(replacements(suppress))
    val parentheticalHtml: String = render(replacements(parenthetical))
    assert(locatedHtml.contains("12"), locatedHtml)
    // citeproc-java 3's native renderer does not honor author-only / suppress-author;
    // those modes still format a normal in-text citation.
    assert(narrativeHtml.toLowerCase.contains("knuth"), narrativeHtml)
    assert(suppressHtml.contains("1979"), suppressHtml)
    assert(parentheticalHtml.toLowerCase.contains("knuth"), parentheticalHtml)
  }

  test("multi-key cite links to the first key's bibliography entry") {
    val bib: Bibliography = bibliography("apa")
    val stub: Xml.Element = Citation.cite(
      Citation.Mode.Parenthetical,
      Seq(Citation.Item("knuth79"), Citation.Item("lamport94"))
    )
    val (replacements, list) = bib.format(Seq(stub))
    val citeHtml: String = render(replacements(stub))
    assert(citeHtml.contains(s"""href="${Citation.entryHref("knuth79")}""""), citeHtml)
    assert(!citeHtml.contains(Citation.entryHref("lamport94")), citeHtml)
    val listHtml: String = render(list.get)
    assert(listHtml.contains(s"""id="${Citation.entryId("knuth79")}""""), listHtml)
    assert(listHtml.contains(s"""id="${Citation.entryId("lamport94")}""""), listHtml)
  }

  test("no bibliography file leaves stubs unresolved and emits no list") {
    val bib: Bibliography = Bibliography(None, "apa", "en-US")
    val stub: Xml.Element = Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item("knuth79")))
    val (replacements, list) = bib.format(Seq(stub))
    assert(list.isEmpty)
    assert(render(replacements(stub)).contains("unresolved-citation"), render(replacements(stub)))
  }

  test("resolve fills bibliography placeholder; unknown keys are reported") {
    val bib: Bibliography = bibliography("apa")
    val stub: Xml.Element = Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item("knuth79")))
    val unknown: Xml.Element = Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item("missing")))
    val xml: Xml.Element = wrap(
      Xml.element(XmlElement.P).setChildren(Chunk(stub)),
      Xml.element(XmlElement.P).setChildren(Chunk(unknown)),
      Citation.listPlaceholder
    )
    val (resolved, labels) = bib.resolve(xml)
    val dumped: String = render(resolved)
    assert(labels == Seq("missing"), labels)
    assert(dumped.toLowerCase.contains("knuth"), dumped)
    assert(!dumped.toLowerCase.contains("lamport"), dumped)
    assert(dumped.contains("unresolved-citation"), dumped)
    assert(dumped.contains("csl-bib-body") || dumped.contains("csl-entry"), dumped)
    val lists: Seq[Xml.Element] =
      resolved.childElements.filter(Citation.isList).toSeq
    assert(lists.size == 1, dumped)
  }

  test("absent data-mode stays parenthetical") {
    val absent: Xml.Element = parse(
      """<span class="citation"><span class="citation-item" data-key="knuth79"></span></span>"""
    )
    assert(Citation.modeOf(absent) == Right(Citation.Mode.Parenthetical))
    val (replacements, _) = bibliography("ieee").format(Seq(absent))
    val html: String = render(replacements(absent))
    assert(html.contains("[1]"), html)
    assert(html.contains(Citation.entryHref("knuth79")), html)
    assert(!html.contains("unresolved-citation"), html)
  }

  test("unknown data-mode is reported and is not a parenthetical citeproc call") {
    val sideways: Xml.Element =
      Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item("knuth79")))
        .set("data-mode", "sideways")
    val parenthetical: Xml.Element =
      Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item("lamport94")))
    val xml: Xml.Element = wrap(
      Xml.element(XmlElement.P).setChildren(Chunk(sideways)),
      Xml.element(XmlElement.P).setChildren(Chunk(parenthetical))
    )
    val (resolved, labels) = bibliography("ieee").resolve(xml)
    val dumped: String = render(resolved)
    assert(labels == Seq("sideways"), labels)
    val rendered: Seq[Xml.Element] = cites(resolved)
    val unresolved: Seq[Xml.Element] = rendered.filter(_.has(Citation.UnresolvedClass))
    assert(unresolved.size == 1, dumped)
    assert(unresolved.head.getText == "knuth79", render(unresolved.head))
    assert(render(unresolved.head).contains("unresolved-citation"), dumped)
    val formatted: Seq[Xml.Element] = rendered.filterNot(_.has(Citation.UnresolvedClass))
    assert(formatted.size == 1, dumped)
    val formattedHtml: String = render(formatted.head)
    assert(formattedHtml.contains("[1]"), formattedHtml)
    assert(formattedHtml.contains(Citation.entryHref("lamport94")), formattedHtml)
    assert(!formattedHtml.contains("[2]"), formattedHtml)
    assert(!dumped.contains("[2]"), dumped)
    assert(!dumped.contains(Citation.entryHref("knuth79")), dumped)
  }

  test("resolve appends bibliography when the page has no placeholder") {
    val bib: Bibliography = bibliography("apa")
    val stub: Xml.Element = Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item("knuth79")))
    val xml: Xml.Element = wrap(Xml.element(XmlElement.P).setChildren(Chunk(stub)))
    val (resolved, labels) = bib.resolve(xml)
    assert(labels.isEmpty)
    val last: Xml.Element = resolved.childElements.last
    assert(Citation.isList(last), render(resolved))
    assert(render(last).toLowerCase.contains("knuth"), render(last))
    assert(render(last).contains(s"""id="${Citation.entryId("knuth79")}""""), render(last))
    assert(render(resolved).contains(s"""href="${Citation.entryHref("knuth79")}""""), render(resolved))
  }

  test("FrontMatter reads bibliography and csl") {
    val frontMatter: FrontMatter = FrontMatter.parse(Some(
      """bibliography: refs.bib
        |csl: chicago-author-date
        |""".stripMargin
    )).toOption.get
    assert(frontMatter.bibliography.contains("refs.bib"))
    assert(frontMatter.csl.contains("chicago-author-date"))
  }

  test("bibliography fragment parse failure records malformed XML and drops the raw HTML") {
    val reporter: RecordingReporter = RecordingReporter()
    val nodes: Xml.Nodes = Bibliography.parseFragment(
      "<!DOCTYPE html [<!ENTITY x \"y\">]><p>a</p>",
      reporter
    )
    assert(nodes.isEmpty)
    assert(reporter.errors.map(_._1) == Seq(PageErrorKind.MalformedXml))
    assert(reporter.errors.head._2 == "malformed bibliography HTML")
    val kept: Xml.Nodes = Bibliography.parseFragment("<i>ok</i><b>too</b>", PageErrorReporter.Silent)
    assert(kept.flatMap(_.asElement).map(_.getName.localName) == Seq("i", "b"))
    val cite: Xml.Element = Bibliography.wrapCite(
      "<!DOCTYPE html [<!ENTITY x \"y\">]><p>a</p>",
      Seq("knuth79"),
      reporter
    )
    assert(cite.getChildren.isEmpty, render(cite))
    assert(!render(cite).contains("<p>a</p>"), render(cite))
  }

  test("Bibliography.load needs both file and style; path is relative to the document") {
    withTempDir: dir =>
      NioFiles.writeString(File(dir, "refs.bib").toPath, knuthLamportBib)
      val loaded: Bibliography = Bibliography.load(dir, Some("refs.bib"), Some("ieee"), Some("de-DE"))
      assert(loaded.contains("knuth79"))
      assert(loaded.style == "ieee")
      assert(loaded.lang == "de-DE")

      val noStyle: Bibliography = Bibliography.load(dir, Some("refs.bib"), None, None)
      assert(!noStyle.contains("knuth79"))

      val noPath: Bibliography = Bibliography.load(dir, None, Some("apa"), None)
      assert(!noPath.contains("knuth79"))

      val missingFile: Bibliography = Bibliography.load(dir, Some("nope.bib"), Some("apa"), None)
      assert(!missingFile.contains("knuth79"))
      val stub: Xml.Element = Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item("knuth79")))
      val (replacements, list) = missingFile.format(Seq(stub), PageErrorReporter.Silent)
      assert(list.isEmpty)
      assert(render(replacements(stub)).contains("unresolved-citation"))
  }
