package org.podval.tools.publish.page

import org.podval.tools.publish.site.Site
import org.podval.tools.publish.util.{Files, SiteOptions}
import org.scalatest.funsuite.AnyFunSuite
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class CitationSpec extends AnyFunSuite:
  private val address: String = "архив НИАБ / фонд 2640 / опись 1 / дело 57"
  private val caseTitle: String = "[не расшифровано] Ревизская сказка 1834 года"
  private val publisher: String = "Архив раннего Хабада, Открытая Тора"
  private val credit: String =
    "Архив раннего Хабада (http://archive.test), Открытая Тора (http://www.opentorah.org/)"
  private val caseUrl: String =
    "http://archive.test/archive/niab/fund/2640/inventory/1/case/57/index.html"

  private val siteConfig: String =
    """title: Архив раннего Хабада
      |description: Case citation
      |url: http://archive.test
      |author: Config Author
      |email: test@archive.test
      |lang: ru
      |attribution:
      |  name: Открытая Тора
      |  link: http://www.opentorah.org/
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
      """<store ref="archive" plural="yes" xmlns:xi="http://www.w3.org/2001/XInclude">
        |  <by selector="archive">
        |    <xi:include href="archive/niab.xml"/>
        |    <xi:include href="archive/books.xml"/>
        |  </by>
        |</store>
        |""".stripMargin,
    "archive/niab.xml" ->
      """<store xmlns:xi="http://www.w3.org/2001/XInclude">
        |  <name lang="ru" n="НИАБ"/>
        |  <by selector="fund">
        |    <xi:include href="niab/fund/2640.xml"/>
        |  </by>
        |</store>
        |""".stripMargin,
    "archive/niab/fund/2640.xml" ->
      """<store n="2640" xmlns:xi="http://www.w3.org/2001/XInclude">
        |  <by selector="inventory">
        |    <xi:include href="2640/inventory/1.xml"/>
        |  </by>
        |</store>
        |""".stripMargin,
    "archive/niab/fund/2640/inventory/1.xml" ->
      """<store n="1" xmlns:xi="http://www.w3.org/2001/XInclude">
        |  <by selector="case">
        |    <xi:include href="1/case/57.xml"/>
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
      """<store ref="book" plural="yes" xmlns:xi="http://www.w3.org/2001/XInclude">
        |  <by selector="book">
        |    <xi:include href="books/book/dubnov.xml"/>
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
        logLevelOpt = Some("WARN")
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
      val casePage: Page = site.pages.pages.find(_.store.exists(_.alias.contains("niab57"))).get
      assert(casePage.publishedPath.toString == "/archive/niab/fund/2640/inventory/1/case/57/index.html")
      assert(PageHeader.collectionAddress(casePage) == address)
      val caseHtml: String = html(target, "archive/niab/fund/2640/inventory/1/case/57/index.html")
      assert(buttons(caseHtml) == 1, caseHtml)
      val citation: String = dataCitation(caseHtml)
      assert(citation == s"$address. $caseTitle. $credit. $caseUrl.", citation)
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
      assert(fund.store.exists(store => !store.isCollection))
      val fundHtml: String = html(target, "archive/niab/fund/2640/index.html")
      assert(buttons(fundHtml) == 0, fundHtml)
      assert(!fundHtml.contains("z:archiveLocation"), fundHtml)

      val book: Page = site.pages.pages.find(_.store.exists(_.alias.contains("dubnov"))).get
      assert(book.store.exists(_.isCollection))
      assert(!book.publishedPath.toString.contains("/dubnov/"), book.publishedPath.toString)
      val bookHtml: String = html(target, book.publishedPath.toString.stripPrefix("/"))
      assert(buttons(bookHtml) == 1, bookHtml)
      val bookCitation: String = dataCitation(bookHtml)
      assert(bookCitation.contains("Вмешательство"), bookCitation)
      assert(bookCitation.contains(book.publishedPath.toString), bookCitation)
      assert(!bookCitation.contains("http://archive.test/dubnov"), bookCitation)

      val search: SearchPage = site.pages.pages.collect { case page: SearchPage => page }.head
      val searchHtml: String = html(target, search.publishedPath.toString.stripPrefix("/"))
      assert(buttons(searchHtml) == 0, searchHtml)
      assert(!searchHtml.contains("z:archiveLocation"), searchHtml)

      val list: EntityListPage = site.pages.pages.collect { case page: EntityListPage => page }.head
      val listHtml: String = html(target, list.publishedPath.toString.stripPrefix("/"))
      assert(buttons(listHtml) == 0, listHtml)
      assert(!listHtml.contains("z:archiveLocation"), listHtml)
  }
