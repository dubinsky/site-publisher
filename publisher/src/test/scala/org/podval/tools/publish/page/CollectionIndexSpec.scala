package org.podval.tools.publish.page

import org.podval.tools.publish.site.{Site, SiteOptions}
import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class CollectionIndexSpec extends AnyFunSuite:
  private val siteConfig: String =
    """title: Collection Fixture
      |description: Collection index tests
      |domain: collection.test
      |author: Test
      |email: test@collection.test
      |lang: ru
      |""".stripMargin

  private def tei(
    abstractText: String,
    date: String = """<date when="1798-08-11">11 августа 1798</date>""",
    author: String = """<author><persName ref="alter-rebbe">the Rebbe</persName></author>""",
    addressee: String = """<persName role="addressee" ref="ab">Someone</persName>""",
    transcriber: String = """<editor role="transcriber"><persName ref="ab">A</persName></editor>""",
    lang: String = "ru",
    pbs: String = """<pb n="000-1"/><pb n="000-2"/>""",
    body: String = "hello"
  ): String =
    s"""<TEI>
       |  <teiHeader>
       |    <fileDesc><titleStmt>
       |      $author
       |      $transcriber
       |    </titleStmt></fileDesc>
       |    <profileDesc>
       |      <abstract>$abstractText</abstract>
       |      <creation>$date</creation>
       |      <correspDesc><correspAction>$addressee</correspAction></correspDesc>
       |    </profileDesc>
       |  </teiHeader>
       |  <text xml:lang="$lang"><body>$pbs<p>$body</p></body></text>
       |</TEI>
       |""".stripMargin

  private val defaultFiles: Map[String, String] = Map(
    "_site_config.yml" -> siteConfig,
    "index.md" ->
      """---
        |title: Home
        |---
        |Home.
        |""".stripMargin,
    "people/alter-rebbe.xml" ->
      """<person>
        |  <persName>Залман Борухович</persName>
        |</person>
        |""".stripMargin,
    "people/ab.xml" ->
      """<person>
        |  <persName>A</persName>
        |</person>
        |""".stripMargin,
    "col.xml" ->
      """<collection n="1" alias="col">
        |  <title>Case</title>
        |  <part n="1" from="000"><title>First arrest</title></part>
        |  <part n="2" from="002"><title>Second arrest</title></part>
        |</collection>
        |""".stripMargin,
    "col/000.xml" -> tei(
      "Cover of <persName ref=\"alter-rebbe\">him</persName>.<note place=\"end\">when exactly</note>"
    ),
    "col/001.xml" -> tei(
      abstractText = "Hebrew testimony",
      lang = "he",
      pbs = """<pb n="001-1"/><pb n="001-2"/>""",
      body = "hebrew"
    ),
    "col/001-ru.xml" -> tei(
      abstractText = "Russian translation",
      lang = "ru",
      pbs = """<pb n="001-1"/>""",
      body = "russian"
    ),
    "col/002.xml" -> tei(
      abstractText = "Later document",
      pbs = """<pb n="002-1"/><pb n="002-2" missing="true"/><pb n="003-1" missing="true" empty="true"/>""",
      body = "later"
    )
  )

  private def withSite(
    extra: Map[String, String] = Map.empty
  )(body: (Site, File) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-collection")
    try
      val dir: File = path.toFile
      (defaultFiles ++ extra).foreach: (relative, content) =>
        Files.write(File(dir, relative), content)
      val target: File = File(dir, "_site")
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(target.getAbsolutePath),
        treatErrorsAsWarnings = true,
        logLevel = Level.WARN
      ))
      site.generate()
      body(site, target)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))

  private def html(target: File, relative: String): String =
    val file: File = File(target, relative)
    assert(file.isFile, s"missing $relative under $target")
    Files.read(file).replaceAll("\\s+", " ").replace("= ", "=")

  private def pageNamed(site: Site, name: String): Page =
    site.pages.pages.find(page => page.title == name || page.titleFromPath == name).get

  test("collection index is a table with part rows, not a page list") {
    withSite(): (_, target) =>
      val index: String = html(target, "col/index.html")
      assert(index.contains("""class="collection-index""""), index)
      assert(index.contains("<thead>"), index)
      assert(index.contains("""scope="col""""), index)
      assert(index.contains("""data-label="Документ""""), index)
      assert(index.contains("Описание"), index)
      assert(index.contains("Дата"), index)
      assert(index.contains("Кто"), index)
      assert(index.contains("Кому"), index)
      assert(index.contains("Язык"), index)
      assert(index.contains("Документ"), index)
      assert(index.contains("Страницы"), index)
      assert(index.contains("Расшифровка"), index)
      assert(index.contains("""class="part-title""""), index)
      assert(index.contains("First arrest"), index)
      assert(index.contains("Second arrest"), index)
      assert(!index.contains("""class="page-list""""), index)
      assert(index.contains("1798-08-11"), index)
      assert(index.contains("""href="/people/alter-rebbe.html""""), index)
      assert(index.contains("""href="/col/000.html""""), index)
      assert(index.contains("""href="/col/000.html#p000-1""""), index)
      assert(index.contains(">000об<"), index)
      val countsAt: Int = index.indexOf("collection-counts")
      val tableAt: Int = index.indexOf("collection-index")
      assert(countsAt >= 0 && countsAt < tableAt, index)
      val counts: String = index.substring(countsAt, index.indexOf("collection-scroll"))
      val countsClose: Int = counts.indexOf("</div>")
      assert(countsClose > counts.indexOf("Документа 3."), counts)
      assert(counts.contains("Документа 3."), counts)
      assert(countsClose > counts.indexOf("<summary>Нет фотографий, пустые: 1</summary>"), counts)
      assert(countsClose > counts.indexOf("<summary>Нет фотографий, с текстом: 1</summary>"), counts)
      assert(!counts.contains("С расшифровкой"), counts)
      assert(!counts.contains("С фотографией"), counts)
      assert(index.contains("<summary>Нет фотографий, пустые: 1</summary>"), index)
      assert(index.contains("""href="/col/002.html#p003-1"""), index)
      assert(index.contains(">003<"), index)
      assert(index.contains("<summary>Нет фотографий, с текстом: 1</summary>"), index)
      assert(index.contains("""href="/col/002.html#p002-2"""), index)
      assert(index.contains(">002об<"), index)
      assert(!index.contains("Без расшифровки"), index)
      assert(!index.contains("Не расшифрованы"), index)
      assert(!index.contains("Отсутствуют фотографии"), index)
      assert(!index.contains("<details open"), index)
  }

  test("untranscribed count is scanned leaves of documents with no text") {
    withSite(Map(
      "col/044.xml" ->
        """<TEI>
          |  <teiHeader>
          |    <fileDesc><titleStmt><author>?</author></titleStmt></fileDesc>
          |    <profileDesc/>
          |  </teiHeader>
          |  <text xml:lang="ru"><body>
          |    <pb n="044-1"/>
          |    <pb n="044-2"/>
          |    <pb n="045-2" missing="true" empty="true"/>
          |  </body></text>
          |</TEI>
          |""".stripMargin
    )): (_, target) =>
      val index: String = html(target, "col/index.html")
      assert(index.contains("Документа 4."), index)
      assert(!index.contains("С расшифровкой"), index)
      assert(!index.contains("С фотографией"), index)
      val untranscribedAt: Int = index.indexOf("<summary>Не расшифрованы: 2</summary>")
      assert(untranscribedAt >= 0, index)
      val untranscribed: String = index.substring(untranscribedAt, index.indexOf("</details>", untranscribedAt))
      assert(untranscribed.contains("""href="/col/044.html#p044-1""""), untranscribed)
      assert(untranscribed.contains(">044<"), untranscribed)
      assert(untranscribed.contains("""href="/col/044.html#p044-2""""), untranscribed)
      assert(untranscribed.contains(">044об<"), untranscribed)
      val withoutLeaves: String = untranscribed
        .replace("""href="/col/044.html#p044-1"""", "")
        .replace("""href="/col/044.html#p044-2"""", "")
      assert(!withoutLeaves.contains("044.html"), withoutLeaves)
      assert(index.contains("<summary>Нет фотографий, пустые: 2</summary>"), index)
      assert(index.contains("""href="/col/044.html#p045-2"""), index)
      val document: String = html(target, "col/044.html")
      assert(document.contains("045об. Нет фотографии. Пустая."), document)
      assert(!document.contains("044. Нет фотографии."), document)
  }

  test("abstract endnotes become numbered footnotes, not inline text") {
    withSite(): (_, target) =>
      def noteNotInline(page: String): Unit =
        val footnotesAt: Int = page.indexOf("""class="footnotes"""")
        assert(footnotesAt >= 0, page)
        assert(page.contains("""class="footnote-link""""), page)
        assert(!page.contains("<note"), page)
        assert(page.substring(footnotesAt).contains("when exactly"), page.substring(footnotesAt))
        assert(!page.contains("table-with-notes"), page)
        assert(!page.contains("table-footnotes"), page)
        assert(page.contains("""id="_footnote_1""""), page)
        val tableAt: Int = page.indexOf("collection-index")
        assert(tableAt < 0 || footnotesAt > tableAt, page)
      noteNotInline(html(target, "col/index.html"))
      noteNotInline(html(target, "col/000.html"))
  }

  test("translations are language links, not table rows") {
    withSite(): (_, target) =>
      val index: String = html(target, "col/index.html")
      val documentColumn: String = index.substring(index.indexOf("collection-index"))
      assert(documentColumn.contains("""href="/col/001.html">001</a>"""), documentColumn)
      assert(!documentColumn.contains("""href="/col/001-ru.html">001</a>"""), documentColumn)
      assert(index.contains("""עברית<br/><a href="/col/001-ru.html">русский</a>"""), index)
      assert(!index.contains("עברית <a"), index)
      assert(index.contains("""data-label="Язык">русский</td>"""), index)
  }

  test("original header links the autonym; translation links back; prev/next skip translations") {
    withSite(): (site, target) =>
      val original: String = html(target, "col/001.html")
      assert(original.contains("""class="nav-item translation""""), original)
      assert(original.contains("русский"), original)
      assert(!original.contains("[ru]"), original)
      assert(original.contains("""hreflang="ru""""), original)
      assert(original.contains("""href="/col/001-ru.html""""), original)
      assert(original.contains("""id="p001-1""""), original)
      val translation: String = html(target, "col/001-ru.html")
      val linkAt: Int = translation.indexOf("""class="nav-item translation"""")
      assert(linkAt >= 0, translation)
      assert(translation.substring(linkAt, linkAt + 200).contains("""href="/col/001.html""""), translation)
      val first: MarkupPage = pageNamed(site, "000").asInstanceOf[MarkupPage]
      val middle: MarkupPage = pageNamed(site, "001").asInstanceOf[MarkupPage]
      val translated: MarkupPage = pageNamed(site, "001-ru").asInstanceOf[MarkupPage]
      val last: MarkupPage = pageNamed(site, "002").asInstanceOf[MarkupPage]
      assert(middle.prev.contains(first), middle.prev)
      assert(middle.next.contains(last), middle.next)
      assert(translated.prev.contains(first), translated.prev)
      assert(translated.next.contains(last), translated.next)
      assert(!first.next.contains(translated), first.next)
  }

  test("date tooltip on index and document header uses Julian default and Russian names") {
    withSite(Map(
      "_site_config.yml" -> (siteConfig + "tei-default-calendar: julian\n")
    )): (_, target) =>
      val index: String = html(target, "col/index.html")
      assert(index.contains("""class="date-ref""""), index)
      assert(index.contains("""<span class="date-tip">"""), index)
      assert(!index.contains("""tei-class="date-tip""""), index)
      assert(index.contains("1798-08-11"), index)
      assert(index.contains("Юлианский"), index)
      assert(index.contains("1798 август 11"), index)
      assert(index.contains("1798 август 22"), index)
      assert(index.contains("5558 Элул 10"), index)
      val doc: String = html(target, "col/000.html")
      assert(doc.contains("document-header"), doc)
      assert(doc.contains("1798-08-11"), doc)
      assert(doc.contains("5558 Элул 10"), doc)
  }

  test("end attributes keep the authored Дата phrase and an uncertainty tooltip") {
    val date: String =
      """<date notBefore="1800-11-15" notAfter="1800-11-16">15 или 16 ноября 1800</date>"""
    withSite(Map(
      "_site_config.yml" -> (siteConfig + "tei-default-calendar: julian\n"),
      "col/003.xml" -> tei(abstractText = "Uncertain day", date = date)
    )): (_, target) =>
      def showsPhrase(page: String): Unit =
        assert(page.contains("15 или 16 ноября 1800"), page)
        assert(page.contains("""class="date-ref""""), page)
        assert(page.contains(">Не раньше<"), page)
        assert(page.contains(">Не позже<"), page)
        assert(!page.contains("1800-11-15..16"), page)
        assert(!page.contains("1800-11-15 \u2013 1800-11-16"), page)
      showsPhrase(html(target, "col/index.html"))
      val doc: String = html(target, "col/003.html")
      assert(doc.contains("document-header"), doc)
      showsPhrase(doc)
  }

  test("whitespace when plus notBefore still wraps the Дата cell") {
    val date: String =
      """<date when="   " notBefore="1800-11-15">15 ноября 1800</date>"""
    withSite(Map(
      "_site_config.yml" -> (siteConfig + "tei-default-calendar: julian\n"),
      "col/003.xml" -> tei(abstractText = "Blank when", date = date)
    )): (_, target) =>
      val doc: String = html(target, "col/003.html")
      assert(doc.contains("""class="date-ref""""), doc)
      assert(doc.contains("15 ноября 1800"), doc)
  }

  test("dotdot when is invalid-date and the document keeps the raw attribute") {
    withSite(Map(
      "col/003.xml" -> tei(
        abstractText = "Old range",
        date = """<date when="1800-11-15..16">15 или 16 ноября 1800</date>"""
      )
    )): (_, target) =>
      val errors: String = html(target, "errors.html")
      assert(errors.contains("""id="invalid-date""""), errors)
      val doc: String = html(target, "col/003.html")
      assert(doc.contains("when=\"1800-11-15..16\""), doc)
      assert(!doc.contains("date-ref"), doc)
  }

  test("collection under a store with includes still publishes TEI documents") {
    withSite(Map(
      "_terms.xml" ->
        """<?xml version="1.0" encoding="UTF-8"?>
          |<Terms>
          |  <term id="archive" selector="yes">
          |    <name lang="en" n="archive" plural="archives"/>
          |    <name lang="ru" n="архив" plural="архивы"/>
          |  </term>
          |</Terms>
          |""".stripMargin,
      "archive.xml" ->
        """<store>
          |  <by selector="archive">
          |    <file>col.xml</file>
          |  </by>
          |</store>
          |""".stripMargin,
      "archive/col.xml" ->
        """<collection n="1">
          |  <title>Nested case</title>
          |</collection>
          |""".stripMargin,
      "archive/col/000.xml" -> tei("Cover of a nested collection document"),
      "archive/stray.md" -> "not in the store\n"
    )): (_, target) =>
      assert(File(target, "archive/col/000.html").isFile, "TEI document under included collection")
      val doc: String = html(target, "archive/col/000.html")
      assert(doc.contains("hello"), doc)
      val index: String = html(target, "archive/col/index.html")
      assert(index.contains("""href="/archive/col/000.html""""), index)
      assert(index.contains("Cover of a nested collection document"), index)
      assert(!File(target, "archive/stray.html").isFile, "unlisted sibling of an include store")
      val errors: String = html(target, "errors.html")
      assert(errors.contains("not in store"), errors)
      assert(errors.contains("stray"), errors)
  }

  test("an unlisted note under an internal index is one NotInStore row") {
    withSite(Map(
      "manual/index.xml" ->
        """<store>
          |  <file>about.md</file>
          |</store>
          |""".stripMargin,
      "manual/about.md" -> "About the manual.\n",
      "manual/stray.md" -> "Not listed.\n"
    )): (_, target) =>
      assert(File(target, "manual/about.html").isFile)
      assert(!File(target, "manual/stray.html").isFile)
      val errors: String = html(target, "errors.html")
      val rows: Int = errors.split("<li>").drop(1).count(_.contains("not listed in store"))
      assert(rows == 1, errors)
      assert(errors.contains("/manual/stray.md"), errors)
  }

  test("an unlisted translation under a membership list is one NotInStore row") {
    withSite(Map(
      "listed.xml" ->
        """<collection n="2">
          |  <title>Listed</title>
          |  <file>000.xml</file>
          |</collection>
          |""".stripMargin,
      "listed/000.xml" -> tei("Listed original"),
      "listed/000-ru.xml" -> tei(
        abstractText = "Unlisted translation",
        lang = "ru",
        body = "translation"
      )
    )): (_, target) =>
      assert(File(target, "listed/000.html").isFile)
      assert(!File(target, "listed/000-ru.html").isFile, "unlisted translation")
      val errors: String = html(target, "errors.html")
      val rows: Int = errors.split("<li>").drop(1).count(_.contains("not listed in store"))
      assert(rows == 1, errors)
      assert(errors.contains("000-ru"), errors)
  }

  test("book pageType uses numeric page names") {
    withSite(Map(
      "book.xml" ->
        """<collection pageType="book">
          |  <title>Book</title>
          |</collection>
          |""".stripMargin,
      "book/084.xml" -> tei(
        abstractText = "A page",
        pbs = """<pb n="84"/>""",
        body = "book"
      )
    )): (_, target) =>
      val index: String = html(target, "book/index.html")
      assert(index.contains("""href="/book/084.html#p84""""), index)
      assert(index.contains(">84<"), index)
      assert(!index.contains("об"), index)
      val errors: String = html(target, "errors.html")
      assert(!errors.contains("unknown pageType"), errors)
  }

  test("omitted pageType is manuscript and a folio typo reports the trimmed token") {
    withSite(Map(
      "folio.xml" ->
        """<collection pageType="folio">
          |  <title>Folio</title>
          |</collection>
          |""".stripMargin,
      "folio/000.xml" -> tei(
        abstractText = "A folio",
        pbs = """<pb n="000-2"/>""",
        body = "folio"
      ),
      "padded.xml" ->
        """<collection pageType=" folio ">
          |  <title>Padded</title>
          |</collection>
          |""".stripMargin,
      "padded/000.xml" -> tei(
        abstractText = "Padded typo",
        pbs = """<pb n="000-2"/>""",
        body = "padded"
      ),
      "blank.xml" ->
        """<collection pageType="">
          |  <title>Blank</title>
          |</collection>
          |""".stripMargin,
      "blank/000.xml" -> tei(
        abstractText = "Blank type",
        pbs = """<pb n="000-2"/>""",
        body = "blank"
      ),
      "spaces.xml" ->
        """<collection pageType="   ">
          |  <title>Spaces</title>
          |</collection>
          |""".stripMargin,
      "spaces/000.xml" -> tei(
        abstractText = "Spaces type",
        pbs = """<pb n="000-2"/>""",
        body = "spaces"
      ),
      "padded-book.xml" ->
        """<collection pageType=" book ">
          |  <title>Padded book</title>
          |</collection>
          |""".stripMargin,
      "padded-book/084.xml" -> tei(
        abstractText = "Padded book",
        pbs = """<pb n="084-2"/>""",
        body = "padded book"
      )
    )): (_, target) =>
      assert(html(target, "col/index.html").contains(">000об<"))
      assert(html(target, "folio/index.html").contains(">000об<"))
      assert(html(target, "padded/index.html").contains(">000об<"))
      assert(html(target, "blank/index.html").contains(">000об<"))
      assert(html(target, "spaces/index.html").contains(">000об<"))
      val paddedBook: String = html(target, "padded-book/index.html")
      assert(paddedBook.contains(">084-2<"), paddedBook)
      assert(!paddedBook.contains("084об"), paddedBook)
      val paddedLeaf: String = html(target, "padded-book/084.html")
      assert(paddedLeaf.contains("""class="pb-name""""), paddedLeaf)
      assert(paddedLeaf.contains(">084-2</span>"), paddedLeaf)
      assert(!paddedLeaf.contains("084об"), paddedLeaf)
      val errors: String = html(target, "errors.html")
      assert(errors.contains("unknown pageType 'folio' (/folio.xml)"), errors)
      assert(errors.contains("unknown pageType 'folio' (/padded.xml)"), errors)
      assert(errors.split("unknown pageType 'folio'").length - 1 == 2, errors)
      assert(!errors.contains("unknown pageType ' folio '"), errors)
      assert(!errors.contains("unknown pageType ''"), errors)
      assert(!errors.contains("unknown pageType '   '"), errors)
      assert(!errors.contains("unknown pageType ' book '"), errors)
      assert(!errors.contains("/blank.xml"), errors)
      assert(!errors.contains("/spaces.xml"), errors)
      assert(!errors.contains("/padded-book.xml"), errors)
      val unknownAt: Int = errors.indexOf("""id="unknown-page-type"""")
      assert(unknownAt >= 0, errors)
      val unknownUl: Int = errors.indexOf("<ul", unknownAt)
      val unknownEnd: Int = errors.indexOf("</ul>", unknownUl)
      val unknownSection: String = errors.substring(unknownUl, unknownEnd)
      assert(unknownSection.contains("unknown pageType 'folio' (/folio.xml)"), unknownSection)
      assert(unknownSection.contains("unknown pageType 'folio' (/padded.xml)"), unknownSection)
      val fileNameAt: Int = errors.indexOf("""id="file-name"""")
      if fileNameAt >= 0 then
        val fileUl: Int = errors.indexOf("<ul", fileNameAt)
        val fileEnd: Int = errors.indexOf("</ul>", fileUl)
        val fileSection: String = errors.substring(fileUl, fileEnd)
        assert(!fileSection.contains("unknown pageType"), fileSection)
  }

  test("ru-RU in the language cell is the catalog code ru") {
    withSite(Map(
      "col/ruru.xml" -> tei(abstractText = "Region tag", lang = "ru-RU", pbs = "", body = "region")
    )): (_, target) =>
      val index: String = html(target, "col/index.html")
      val link: Int = index.indexOf("""href="/col/ruru.html"""")
      assert(link >= 0, index)
      val row: String = index.substring(index.lastIndexOf("<tr", link), index.indexOf("</tr>", link))
      assert(row.contains("""class="language" data-label="Язык">русский"""), row)
      assert(!row.contains("ru-RU"), row)
      val page: String = html(target, "col/ruru.html")
      val root: String = page.substring(page.indexOf("<html"), page.indexOf(">", page.indexOf("<html")) + 1)
      assert(root.contains("""lang="ru""""), root)
      assert(!root.contains("ru-RU"), root)
  }

  test("language suffix must match text xml:lang") {
    withSite(Map(
      "col/004-en.xml" -> tei(abstractText = "Mismatch", lang = "ru", pbs = "", body = "x")
    )): (_, target) =>
      val errors: String = html(target, "errors.html")
      assert(errors.contains("file name"), errors)
      assert(errors.contains("004-en"), errors)
  }
