package org.podval.tools.publish.page

import org.podval.tools.publish.markup.StoreIndex
import org.podval.tools.publish.site.{Site, SiteOptions}
import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class CitationSpec extends AnyFunSuite:
  private val address: String = "архив НИАБ / фонд 2640 / опись 1 / дело 57"
  private val caseTitle: String = "[не расшифровано] Ревизская сказка 1834 года"
  private val publisher: String = "Архив раннего Хабада, Открытая Тора"
  private val credit: String =
    "Архив раннего Хабада (archive.test), Открытая Тора (www.opentorah.org)"
  private val caseUrl: String =
    "https://archive.test/archive/niab/fund/2640/inventory/1/case/57/"

  private val siteConfig: String =
    """title: Архив раннего Хабада
      |description: Case citation
      |domain: archive.test
      |author: Config Author
      |email: test@archive.test
      |lang: ru
      |attribution:
      |  name: Открытая Тора
      |  domain: www.opentorah.org
      |search:
      |  enabled: true
      |""".stripMargin

  private val terms: String =
    """<?xml version="1.0" encoding="UTF-8"?>
      |<Terms>
      |  <term id="archive" selector="yes">
      |    <name lang="en" n="archive" plural="archives"/>
      |    <name lang="ru" n="архив" plural="архивы"/>
      |  </term>
      |  <term id="fund" selector="yes">
      |    <name lang="en" n="fund"/>
      |    <name lang="ru" n="фонд"/>
      |  </term>
      |  <term id="inventory" selector="yes">
      |    <name lang="en" n="inventory"/>
      |    <name lang="ru" n="опись"/>
      |  </term>
      |  <term id="case" selector="yes">
      |    <name lang="en" n="case" plural="cases"/>
      |    <name lang="ru" n="дело" plural="дела"/>
      |  </term>
      |  <term id="book" selector="yes">
      |    <name lang="en" n="book" plural="books"/>
      |    <name lang="ru" n="книга" plural="книги"/>
      |  </term>
      |</Terms>
      |""".stripMargin

  private val files: Map[String, String] = Map(
    "_site_config.yml" -> siteConfig,
    "_terms.xml" -> terms,
    "index.md" ->
      """---
        |title: Home
        |---
        |Home.
        |""".stripMargin,
    "archive.xml" ->
      """<store ref="archive" plural="yes">
        |  <by selector="archive">
        |    <file>niab.xml</file>
        |    <file>books.xml</file>
        |  </by>
        |</store>
        |""".stripMargin,
    "archive/niab.xml" ->
      """<store>
        |  <name lang="ru" n="НИАБ"/>
        |  <by selector="fund">
        |    <file>2640.xml</file>
        |  </by>
        |</store>
        |""".stripMargin,
    "archive/niab/fund/2640.xml" ->
      """<store n="2640">
        |  <by selector="inventory">
        |    <file>1.xml</file>
        |  </by>
        |</store>
        |""".stripMargin,
    "archive/niab/fund/2640/inventory/1.xml" ->
      """<store n="1">
        |  <by selector="case">
        |    <file>57.xml</file>
        |  </by>
        |</store>
        |""".stripMargin,
    "archive/niab/fund/2640/inventory/1/case/57.xml" ->
      s"""<collection n="57" alias="niab57">
         |  <title>$caseTitle</title>
         |</collection>
         |""".stripMargin,
    "archive/niab/fund/2640/inventory/1/case/57/000.xml" ->
      """<TEI>
        |  <teiHeader><fileDesc><titleStmt><title>t</title></titleStmt></fileDesc></teiHeader>
        |  <text><body><p>hello</p></body></text>
        |</TEI>
        |""".stripMargin,
    "archive/books.xml" ->
      """<store ref="book" plural="yes">
        |  <by selector="book">
        |    <file>dubnov.xml</file>
        |  </by>
        |</store>
        |""".stripMargin,
    "archive/books/book/dubnov.xml" ->
      """<collection alias="dubnov">
        |  <name lang="ru" n="Дубнов"/>
        |  <title>Вмешательство</title>
        |</collection>
        |""".stripMargin,
    "name.xml" ->
      """<entityLists>
        |  <title>Имена</title>
        |  <listPerson n="jews" role="jew"><title>Жиды</title></listPerson>
        |  <listPlace n="places"><title>Места</title></listPlace>
        |</entityLists>
        |""".stripMargin,
    "name/ab.xml" ->
      """<person role="jew">
        |  <persName>A</persName>
        |</person>
        |""".stripMargin,
    "name/minsk.xml" ->
      """<place>
        |  <placeName>Минск</placeName>
        |</place>
        |""".stripMargin
  )

  private def withSite(body: (Site, File) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-citation")
    try
      val dir: File = path.toFile
      files.foreach: (relative, content) =>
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

  private def dataCitation(page: String): String =
    val key: String = """data-citation=""""
    val at: Int = page.indexOf(key)
    assert(at >= 0, page)
    val start: Int = at + key.length
    page.substring(start, page.indexOf('"', start))

  private def jsonLd(page: String): String =
    val key: String = """application/ld+json">"""
    val at: Int = page.indexOf(key)
    assert(at >= 0, page)
    val start: Int = at + key.length
    page.substring(start, page.indexOf("</script>", start))

  private def buttons(page: String): Int =
    page.split("""class="citation-copy"""").length - 1

  test("a collection copies its address and a fund, a book, search, and a name list do not share it") {
    withSite: (site, target) =>
      val casePage: Page = site.pages.pages.find(_.store.exists(content =>
        content.alias match
          case StoreIndex.ParsedAlias.Good(file) => file.name == "niab57"
          case StoreIndex.ParsedAlias.Absent | StoreIndex.ParsedAlias.Bad(_) => false
      )).get
      assert(casePage.publishedPath.toString == "/archive/niab/fund/2640/inventory/1/case/57/index.html")
      assert(ArchivePath.collectionAddress(casePage) == address)
      val caseHtml: String = html(target, "archive/niab/fund/2640/inventory/1/case/57/index.html")
      assert(buttons(caseHtml) == 1, caseHtml)
      val citation: String = dataCitation(caseHtml)
      val sentence: String = CitationSentence.of(casePage)
      assert(sentence == s"$address. $caseTitle. $credit. $caseUrl.", sentence)
      assert(citation == sentence, citation)
      assert(!citation.contains("/niab57"), citation)
      assert(!citation.contains("Расшифровка"), citation)
      assert(!citation.contains("Перевод"), citation)
      assert(caseHtml.contains("""name="z:itemType" content="document""""), caseHtml)
      assert(caseHtml.contains(s"""name="z:archiveLocation" content="$address""""), caseHtml)
      assert(!caseHtml.contains("citation_author"), caseHtml)
      assert(!caseHtml.contains("citation_date"), caseHtml)
      assert(citation.contains("1834"), citation)
      assert(caseHtml.contains(s"""name="citation_publisher" content="$publisher""""), caseHtml)
      assert(!caseHtml.contains("""name="author""""), caseHtml)
      val ld: String = jsonLd(caseHtml)
      assert(!ld.contains(""""author""""), ld)
      assert(!ld.contains("Config Author"), ld)

      val fund: Page = site.pages.pages.find(_.publishedPath.toString == "/archive/niab/fund/2640/index.html").get
      assert(fund.store.exists(_.isInstanceOf[PlainStore]))
      val fundHtml: String = html(target, "archive/niab/fund/2640/index.html")
      assert(buttons(fundHtml) == 0, fundHtml)
      assert(!fundHtml.contains("z:archiveLocation"), fundHtml)

      val book: Page = site.pages.pages.find(_.store.exists(content =>
        content.alias match
          case StoreIndex.ParsedAlias.Good(file) => file.name == "dubnov"
          case StoreIndex.ParsedAlias.Absent | StoreIndex.ParsedAlias.Bad(_) => false
      )).get
      assert(book.store.exists(_.isInstanceOf[CollectionContent]))
      assert(!book.publishedPath.toString.contains("/dubnov/"), book.publishedPath.toString)
      val bookHtml: String = html(target, book.publishedPath.toString.stripPrefix("/"))
      assert(buttons(bookHtml) == 1, bookHtml)
      val bookCitation: String = dataCitation(bookHtml)
      assert(bookCitation.contains("Вмешательство"), bookCitation)
      assert(bookCitation.contains(book.publicPath), bookCitation)
      assert(!bookCitation.contains("https://archive.test/dubnov"), bookCitation)

      val search: SearchPage = site.pages.pages.collect { case page: SearchPage => page }.head
      val searchHtml: String = html(target, search.publishedPath.toString.stripPrefix("/"))
      assert(buttons(searchHtml) == 0, searchHtml)
      assert(!searchHtml.contains("z:archiveLocation"), searchHtml)

      val list: EntityListPage = site.pages.pages.collect { case page: EntityListPage => page }.head
      val listHtml: String = html(target, list.publishedPath.toString.stripPrefix("/"))
      assert(buttons(listHtml) == 0, listHtml)
      assert(!listHtml.contains("z:archiveLocation"), listHtml)
  }

  private def generate(extra: Map[String, String])(body: (Site, File) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-missing-bib")
    try
      val dir: File = path.toFile
      val sources: Map[String, String] = Map(
        "_site_config.yml" ->
          """title: Citations
            |description: missing bibliography
            |domain: cite.test
            |author: Test
            |email: test@cite.test
            |lang: en
            |""".stripMargin,
        "index.md" -> "Home.\n"
      ) ++ extra
      sources.foreach: (relative, content) =>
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

  private def times(haystack: String, needle: String): Int =
    haystack.split(java.util.regex.Pattern.quote(needle), -1).length - 1

  test("a missing bibliography file is a page error and cites stay unresolved") {
    generate(Map(
      "cite.md" ->
        """---
          |bibliography: nope.bib
          |csl: apa
          |---
          |See [@knuth79].
          |""".stripMargin
    )): (_, target) =>
      val errors: String = html(target, "errors.html")
      val sentence: String = "missing bibliography: missing bibliography 'nope.bib'"
      assert(times(errors, sentence) == 1, errors)
      assert(errors.contains("""id="missing-bibliography""""), errors)
      assert(errors.contains("""id="unknown-citation""""), errors)
      assert(errors.contains("unknown citation 'knuth79'"), errors)
      val page: String = html(target, "cite.html")
      assert(page.contains("unresolved-citation"), page)
      assert(!page.contains("""class="bibliography""""), page)
      assert(!page.contains("csl-bib-body"), page)
  }

  test("csl without a bibliography file is a page error and generate returns") {
    generate(Map(
      "cite.md" ->
        """---
          |csl: apa
          |---
          |Body.
          |""".stripMargin
    )): (_, target) =>
      val errors: String = html(target, "errors.html")
      val sentence: String = "missing bibliography: missing bibliography file for csl 'apa'"
      assert(times(errors, sentence) == 1, errors)
      assert(errors.contains("""id="missing-bibliography""""), errors)
  }

  test("a missing bibliography file is a page error even without csl") {
    generate(Map(
      "cite.md" ->
        """---
          |bibliography: nope.bib
          |---
          |See [@knuth79].
          |""".stripMargin
    )): (_, target) =>
      val errors: String = html(target, "errors.html")
      val sentence: String = "missing bibliography: missing bibliography 'nope.bib'"
      assert(times(errors, sentence) == 1, errors)
      assert(errors.contains("""id="missing-bibliography""""), errors)
  }

  test("neither bibliography nor csl is a missing-bibliography error") {
    generate(Map(
      "cite.md" -> "Body.\n"
    )): (_, target) =>
      val errors: String = html(target, "errors.html")
      assert(!errors.contains("missing-bibliography"), errors)
  }

  test("a chunked page records a missing bibliography once") {
    generate(Map(
      "cite.md" ->
        """---
          |title: Chunked
          |chunk: true
          |chunk-depth: 2
          |bibliography: nope.bib
          |csl: apa
          |---
          |Preamble of the chunked document.

          |## Alpha

          |Alpha preamble, before subsections.

          |### Alpha One

          |First leaf.
          |""".stripMargin
    )): (_, target) =>
      val chunk: File = File(target, "cite/Alpha.html")
      val listed: String = Option(File(target, "cite").list()).map(_.mkString(", ")).getOrElse("no cite directory")
      assert(chunk.isFile, listed)
      val errors: String = html(target, "errors.html")
      val sentence: String = "missing bibliography: missing bibliography 'nope.bib'"
      assert(times(errors, sentence) == 1, errors)
      assert(errors.contains("""id="missing-bibliography""""), errors)
  }
