package org.podval.tools.publish.markup

import org.podval.tools.publish.site.{Site, SiteOptions}
import org.podval.tools.publish.util.{Files, IdGenerator}
import org.podval.xml.{HtmlXmlWriterConfig, Xml, XmlAttribute, XmlParser, XmlElement}
import org.scalatest.funsuite.AnyFunSuite
import zio.blocks.chunk.Chunk
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class SectionSpec extends AnyFunSuite:
  private def teiHead: String = TeiMarkup.tei2Html.elementName(XmlElement.Head)

  private def render(element: Xml.Element): String = HtmlXmlWriterConfig.render(element)

  private def normalizeTree(xml: Xml.Element): Xml.Element =
    val ids: IdGenerator = IdGenerator("_id")
    xml.transform(Section.normalize(_, ids))

  test("normalize copies xml:id to id") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow(
      """<div xml:id="colophon"><p>body</p></div>"""
    )
    assert(xml.get(XmlAttribute.XmlId).contains("colophon"))
    val copied: Xml.Element = xml.copyXmlId
    assert(copied.getId.contains("colophon"))
    assert(copied.get(XmlAttribute.XmlId).contains("colophon"))
  }

  test("copyXmlId does not overwrite an existing id") {
    val xml: Xml.Element = Xml
      .element(XmlElement.Div)
      .setId("keep")
      .set(XmlAttribute.XmlId, "other")
    assert(xml.copyXmlId.getId.contains("keep"))
  }

  test("normalize adds permalinks from the section id for HTML headings") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow(
      """<div><h2 id="colophon">Colophon</h2><p>body</p></div>"""
    )
    val nested: Xml.Element = xml.setChildren(HtmlMarkup.nestSections(xml.getChildren))
    val normalized: Xml.Element = normalizeTree(nested)
    val rendered: String = render(normalized)
    assert(rendered.contains("""class="section""""))
    assert(rendered.contains("""id="colophon""""))
    assert(rendered.contains("""class="anchor""""))
    assert(rendered.contains("""class="link""""))
    assert(rendered.contains("""class="heading""""))
    assert(rendered.contains("""href="#colophon""""))
    assert(!rendered.contains("""<h2 id="colophon""""))
  }

  test("normalize uses the section id when the heading has none") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow(
      """<div><h2>Notes</h2><p>body</p></div>"""
    )
    val nested: Xml.Element = xml.setChildren(HtmlMarkup.nestSections(xml.getChildren))
    val normalized: Xml.Element = normalizeTree(nested)
    val rendered: String = render(normalized)
    assert(rendered.contains("""id="Notes""""))
    assert(rendered.contains("""href="#Notes""""))
  }

  test("heading skips leading non-heading children") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow(
      """<div xml:id="meth"><pb n="1"/><fw type="pageNum">3</fw><head>Methodology</head><p>body</p></div>"""
    )
    val converted: Xml.Element = xml.transform(element =>
      if element.isElement(XmlElement.Head) then element.rename(teiHead) else element
    )
    val marked: Xml.Element = TeiMarkup.markHeadedDivs(converted)
    val header: Xml.Element = Section.heading(marked).get
    assert(header.isNamed(teiHead))
    assert(header.getText == "Methodology")
    assert(Section.is(marked))
  }

  test("TEI marks only headed divs; grouping divs stay unmarked") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow(
      """<div>
        |  <div><p>wrapper</p>
        |    <div xml:id="meth"><head>Methodology</head><p>body</p></div>
        |  </div>
        |</div>"""
    )
    val converted: Xml.Element = xml.transform(element =>
      if element.isElement(XmlElement.Head) then element.rename(teiHead) else element
    )
    val marked: Xml.Element = TeiMarkup.markHeadedDivs(converted)
    val outer: Xml.Element = marked.childElements.head
    val inner: Xml.Element = outer.childElements.find(_.isElement(XmlElement.Div)).get
    assert(!Section.is(marked))
    assert(!Section.is(outer))
    assert(Section.is(inner))
  }

  test("Toc walks through non-section wrappers to headed sections") {
    val inner: Xml.Element = Section
      .mark(Xml.element(XmlElement.Div))
      .setId("meth")
      .setChildren(Chunk(
        Section.markHeading(Xml.element(teiHead).setChildren(Chunk(Xml.text("Methodology")))),
        Xml.element(XmlElement.P).setChildren(Chunk(Xml.text("body")))
      ))
    val grouping: Xml.Element = Xml.element(XmlElement.Div).setChildren(Chunk(
      Xml.element(XmlElement.P).setChildren(Chunk(Xml.text("wrapper"))),
      inner
    ))
    val root: Xml.Element = Xml.element("TEI").setChildren(Chunk(grouping))
    val toc: Toc = Toc(root, PageErrorReporter.Silent)
    assert(toc.flatten.map(_.id) == Seq("meth"))
    assert(toc.flatten.head.title == "Methodology")
  }

  test("normalize adds permalinks for TEI tei-head using the div id") {
    val section: Xml.Element = Section
      .mark(Xml.element(XmlElement.Div))
      .set(XmlAttribute.XmlId, "methodology")
      .setChildren(Chunk(
        Section.markHeading(Xml.element(teiHead).setChildren(Chunk(Xml.text("Methodology")))),
        Xml.element(XmlElement.P).setChildren(Chunk(Xml.text("body")))
      ))
    val normalized: Xml.Element = Section.normalize(section, IdGenerator("_id"))
    val rendered: String = render(normalized)
    assert(normalized.getId.contains("methodology"))
    assert(rendered.contains("""id="methodology""""))
    assert(rendered.contains("""class="heading""""))
    assert(rendered.contains("""href="#methodology""""))
    assert(rendered.contains("Methodology"))
    assert(!rendered.contains("<tei-head id="))
  }

  private def parse(xml: String): Xml.Element = XmlParser.parseXmlOrThrow(xml)

  private def ir(processed: Xml.Element): Xml.Element =
    normalizeTree(processed)

  private def tocTitles(xml: Xml.Element): Seq[(String, String)] =
    Toc(xml, PageErrorReporter.Silent).flatten.map(section => (section.id, section.title))

  private def assertPermalink(rendered: String, id: String, title: String): Unit =
    assert(rendered.contains(s"""id="$id""""), rendered)
    assert(rendered.contains(s"""href="#$id""""), rendered)
    assert("""class="[^"]*heading""".r.findFirstIn(rendered).isDefined, rendered)
    assert(rendered.contains("""class="anchor""""), rendered)
    assert(rendered.contains("""class="link""""), rendered)
    assert(rendered.contains(title), rendered)
    assert(!rendered.contains(s"""<h2 id="$id""""), rendered)
    assert(!rendered.contains(s"""<h3 id="$id""""), rendered)
    assert(!rendered.contains(s"""<tei-head id="$id""""), rendered)

  test("HTML nested headings become nested sections with permalinks") {
    val xml: Xml.Element = parse(
      """<div><h1>Book</h1><p>intro</p><h2 id="chapter">Chapter</h2><p>chap</p><h3 id="notes">Notes</h3><p>sec</p></div>"""
    )
    val processed: Xml.Element = HtmlMarkup.process(xml, PageErrorReporter.Silent).body
    val normalized: Xml.Element = ir(processed)
    val rendered: String = render(normalized)
    assertPermalink(rendered, "chapter", "Chapter")
    assertPermalink(rendered, "notes", "Notes")
    assert(tocTitles(normalized) == Seq("chapter" -> "Chapter", "notes" -> "Notes"))
    val top: Section = Toc(normalized, PageErrorReporter.Silent).sections.head
    assert(top.id == "chapter")
    assert(top.sections.map(_.id) == Seq("notes"))
  }

  test("Markdown nested headings become nested sections with permalinks") {
    val xml: Xml.Element = MarkdownMarkup.parseOrThrow(
      """# Book
        |intro
        |## Chapter
        |chap
        |### Notes
        |sec
        |""".stripMargin,
      File("t.md")
    )
    val processed: Xml.Element = HtmlMarkup.process(MarkdownMarkup.convert(xml), PageErrorReporter.Silent).body
    val normalized: Xml.Element = ir(processed)
    val rendered: String = render(normalized)
    assertPermalink(rendered, "Chapter", "Chapter")
    assertPermalink(rendered, "Notes", "Notes")
    assert(tocTitles(normalized) == Seq("Chapter" -> "Chapter", "Notes" -> "Notes"))
  }

  test("AsciiDoc nested headings become nested sections with permalinks") {
    val xml: Xml.Element = AsciiDocMarkup.parseOrThrow(
      """= Book
        |
        |intro
        |
        |== Chapter
        |
        |chap
        |
        |=== Notes
        |
        |sec
        |""".stripMargin,
      File("t.adoc").getAbsoluteFile
    )
    val processed: Xml.Element = HtmlMarkup.process(AsciiDocMarkup.cleanup(xml), PageErrorReporter.Silent).body
    val normalized: Xml.Element = ir(processed)
    val rendered: String = render(normalized)
    assertPermalink(rendered, "Chapter", "Chapter")
    assertPermalink(rendered, "Notes", "Notes")
    assert(tocTitles(normalized) == Seq("Chapter" -> "Chapter", "Notes" -> "Notes"))
  }

  test("TEI headed divs, grouping wrappers, leading pb, nested sections") {
    val xml: Xml.Element = parse(
      """<TEI><text><body>
        |<div><p>bundle</p>
        |  <div xml:id="meth"><pb n="1"/><head>Methodology</head><p>body</p>
        |    <div xml:id="notes"><head>Notes</head><p>sec</p></div>
        |  </div>
        |</div>
        |</body></text></TEI>"""
    )
    val processed: Xml.Element = TeiMarkup.process(xml, PageErrorReporter.Silent).body
    val normalized: Xml.Element = ir(processed)
    val rendered: String = render(normalized)
    assertPermalink(rendered, "meth", "Methodology")
    assertPermalink(rendered, "notes", "Notes")
    assert(tocTitles(normalized) == Seq("meth" -> "Methodology", "notes" -> "Notes"))
    val top: Section = Toc(normalized, PageErrorReporter.Silent).sections.head
    assert(top.id == "meth")
    assert(top.sections.map(_.id) == Seq("notes"))
  }

  test("DocBook nested sections become headed div.section with db-title") {
    val xml: Xml.Element = parse(
      """<article>
        |  <section xml:id="meth"><title>Methodology</title><para>body</para>
        |    <section xml:id="notes"><title>Notes</title><para>sec</para></section>
        |  </section>
        |</article>"""
    )
    val processed: Xml.Element = DocBookMarkup.process(xml, PageErrorReporter.Silent).body
    val normalized: Xml.Element = ir(processed)
    val rendered: String = render(normalized)
    assertPermalink(rendered, "meth", "Methodology")
    assertPermalink(rendered, "notes", "Notes")
    assert(tocTitles(normalized) == Seq("meth" -> "Methodology", "notes" -> "Notes"))
    val top: Section = Toc(normalized, PageErrorReporter.Silent).sections.head
    assert(top.id == "meth")
    assert(top.sections.map(_.id) == Seq("notes"))
    assert(rendered.contains("<db-title"), rendered)
  }

  private def tocHtml(toc: Toc, current: Option[String], tocDepth: Int = 2): String =
    HtmlXmlWriterConfig.render(toc.html(current, tocDepth, sectionHref = id => s"$id.html#$id"))

  test("chunked TOC expands current path and leaves other branches as titles") {
    val a1: Section = Section("a1", "A1", Seq.empty)
    val a2: Section = Section("a2", "A2", Seq.empty)
    val b1: Section = Section("b1", "B1", Seq.empty)
    val b2: Section = Section("b2", "B2", Seq.empty)
    val a: Section = Section("a", "A", Seq(a1, a2))
    val b: Section = Section("b", "B", Seq(b1, b2))
    val toc: Toc = new Toc(Seq(a, b))
    val full: String = tocHtml(toc, None)
    assert(full.contains("A1"))
    assert(full.contains("B1"))
    assert(!full.contains("toc-current"))
    val chunk: String = tocHtml(toc, Some("a1"))
    assert(chunk.contains("A1"))
    assert(chunk.contains("A2"))
    assert(chunk.contains("""class="toc-section toc-current""""))
    assert(chunk.contains("""class="toc-section toc-ancestor""""))
    assert(chunk.contains(">B<") || chunk.contains(">B</a>"))
    assert(!chunk.contains("B1"), chunk)
    assert(!chunk.contains("B2"), chunk)
  }

  test("marked section without a heading is a defect") {
    val section: Xml.Element = Section
      .mark(Xml.element(XmlElement.Div))
      .setId("foo")
      .setChildren(Chunk(Xml.element(XmlElement.P).setChildren(Chunk(Xml.text("body")))))
    val thrown: IllegalStateException = intercept[IllegalStateException]:
      Toc(section, PageErrorReporter.Silent)
    assert(thrown.getMessage.contains("foo"), thrown.getMessage)
  }

  test("empty section heading is reported") {
    var reported: Option[(PageErrorKind, String)] = None
    val reporter: PageErrorReporter = new PageErrorReporter:
      override def error(
        kind: PageErrorKind,
        message: String,
        cause: Option[Throwable] = None
      ): Unit = reported = Some((kind, message))
    val section: Xml.Element = Section
      .mark(Xml.element(XmlElement.Div))
      .setId("foo")
      .setChildren(Chunk(
        Section.markHeading(Xml.element("h2")),
        Xml.element(XmlElement.P).setChildren(Chunk(Xml.text("body")))
      ))
    val toc: Toc = Toc(section, reporter)
    assert(reported.contains((PageErrorKind.NoTitle, "No title on section foo")))
    assert(toc.flatten.head.title == "foo")
  }

  test("resolveSection finds a nested section by title or id") {
    val notes: Section = Section("notes", "Notes", Seq.empty)
    val chapter: Section = Section("chapter", "Chapter", Seq(notes))
    val toc: Toc = new Toc(Seq(chapter, Section("other", "Other", Seq.empty)))
    assert(toc.resolveSection(Seq("Notes")).map(_.id).contains("notes"))
    assert(toc.resolveSection(Seq("notes")).map(_.id).contains("notes"))
    assert(toc.resolveSection(Seq("Chapter", "Notes")).map(_.id).contains("notes"))
    val branched: Toc = new Toc(Seq(
      Section("a", "A", Seq(Section("a1", "A1", Seq.empty))),
      Section("b", "B", Seq(Section("b1", "B1", Seq.empty)))
    ))
    assert(branched.resolveSection(Seq("B1")).map(_.id).contains("b1"))
    assert(branched.resolveSection(Seq("A1")).map(_.id).contains("a1"))
  }

  test("resolveSection does not match the first section for an unknown name") {
    val toc: Toc = new Toc(Seq(Section("a", "A", Seq(Section("a1", "A1", Seq.empty)))))
    assert(toc.resolveSection(Seq("nope")).isEmpty)
    assert(toc.resolveSection(Seq("A", "nope")).isEmpty)
  }

  test("unchunked TOC still lists every branch to tocDepth") {
    val a1: Section = Section("a1", "A1", Seq.empty)
    val b1: Section = Section("b1", "B1", Seq.empty)
    val toc: Toc = new Toc(Seq(Section("a", "A", Seq(a1)), Section("b", "B", Seq(b1))))
    val rendered: String = HtmlXmlWriterConfig.render(toc.html(None, tocDepth = 2, sectionHref = id => s"#$id"))
    assert(rendered.contains("A1"))
    assert(rendered.contains("B1"))
  }

  // An empty heading is PageErrorKind.NoTitle. The id="inside" anchor is what used to be
  // gathered under a section that had no id.
  test("empty heading renders with a generated section id") {
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-blank-heading")
    try
      val dir: File = path.toFile
      Files.write(
        File(dir, "_site_config.yml"),
        """title: Blank Heading
          |description: empty section heading
          |domain: blank.test
          |author: Test
          |email: test@blank.test
          |""".stripMargin
      )
      Files.write(File(dir, "index.md"), "Home.\n")
      Files.write(
        File(dir, "blank.html"),
        """---
          |title: Blank
          |---
          |<h2> </h2>
          |<p>Body stays. <a id="inside" href="#inside">inside</a></p>
          |""".stripMargin
      )
      val target: File = File(dir, "_site")
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(target.getAbsolutePath),
        treatErrorsAsWarnings = true,
        logLevel = Level.WARN
      ))
      site.generate()
      val file: File = File(target, "blank.html")
      assert(file.isFile, file.getPath)
      val page: String = Files.read(file).replaceAll("\\s+", " ").replace("= ", "=")
      assert(page.contains("Body stays."), page)
      assert(page.contains("""id="inside""""), page)
      val at: Int = page.indexOf("""class="section"""")
      assert(at >= 0, page)
      val start: Int = page.lastIndexOf("<", at)
      val end: Int = page.indexOf(">", at)
      val tag: String = page.substring(start, end + 1)
      assert(tag.startsWith("<div"), tag)
      assert(tag.contains("""id="_generated_id1""""), tag)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
  }

  test("generated page suffixes a duplicate heading id") {
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-dup-heading")
    try
      val dir: File = path.toFile
      Files.write(
        File(dir, "_site_config.yml"),
        """title: Dup Heading
          |description: duplicate heading ids
          |domain: dup.test
          |author: Test
          |email: test@dup.test
          |""".stripMargin
      )
      Files.write(File(dir, "index.md"), "Home.\n")
      Files.write(File(dir, "notes.md"), "## Notes\n\nOne.\n\n## Notes\n\nTwo.\n")
      val target: File = File(dir, "_site")
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(target.getAbsolutePath),
        treatErrorsAsWarnings = true,
        logLevel = Level.WARN
      ))
      site.generate()
      val page: String = Files.read(File(target, "notes.html"))
      assert(page.contains("""id="Notes""""), page)
      assert(page.contains("""id="Notes-2""""), page)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
  }

  test("duplicate generated heading ids get a numeric suffix") {
    var reported: Seq[PageErrorKind] = Seq.empty
    val reporter: PageErrorReporter = new PageErrorReporter:
      override def error(
        kind: PageErrorKind,
        message: String,
        cause: Option[Throwable] = None
      ): Unit = reported = reported :+ kind
    val first: Xml.Element = Section.mark(Xml.element(XmlElement.Div)).setId("Notes").setChildren(Chunk(
      Section.markHeading(Xml.element("h2").setChildren(Chunk(Xml.text("Notes")))),
      Xml.element(XmlElement.P).setChildren(Chunk(Xml.text("one")))
    ))
    val second: Xml.Element = Section.mark(Xml.element(XmlElement.Div)).setId("Notes").setChildren(Chunk(
      Section.markHeading(Xml.element("h2").setChildren(Chunk(Xml.text("Notes")))),
      Xml.element(XmlElement.P).setChildren(Chunk(Xml.text("two")))
    ))
    val xml: Xml.Element = Xml.element(XmlElement.Div).setChildren(Chunk(first, second))
    val uniqued: Xml.Element = GeneratedIds.uniquify(xml, reporter)
    val ids: Seq[String] = uniqued.gather(el => Option.when(Section.is(el))(el.getId.getOrElse(""))).toSeq
    assert(ids == Seq("Notes", "Notes-2"), render(uniqued))
    assert(reported.contains(PageErrorKind.Duplicate), reported.toString)
  }
