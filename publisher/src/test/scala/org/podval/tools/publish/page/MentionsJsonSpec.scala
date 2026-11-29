package org.podval.tools.publish.page

import org.eclipse.jgit.api.{Git as JGit}
import org.eclipse.jgit.lib.PersonIdent
import org.podval.tools.publish.markup.{EntityKind, EntityListSpec}
import org.podval.tools.publish.site.{Seo, Site}
import org.podval.tools.publish.util.{Files, Json, SiteOptions}
import org.podval.xml.{Xml, XmlError, XmlParser}
import org.scalatest.funsuite.AnyFunSuite
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class MentionsJsonSpec extends AnyFunSuite:
  private val siteConfig: String =
    """title: Archive Fixture
      |description: Mentions JSON
      |url: http://archive.test
      |author: Test
      |email: test@archive.test
      |lang: ru
      |""".stripMargin

  private val terms: String =
    """<?xml version="1.0" encoding="UTF-8"?>
      |<Terms>
      |  <term id="archive" selector="yes">
      |    <name lang="en" n="archive" plural="archives"/>
      |    <name lang="ru" n="архив" plural="архивы"/>
      |  </term>
      |  <term id="category" selector="yes">
      |    <name lang="en" n="category"/>
      |    <name lang="ru" n="категория"/>
      |  </term>
      |  <term id="division" selector="yes">
      |    <name lang="en" n="division"/>
      |    <name lang="ru" n="отдел"/>
      |  </term>
      |  <term id="inventory" selector="yes">
      |    <name lang="en" n="inventory"/>
      |    <name lang="ru" n="опись"/>
      |  </term>
      |  <term id="case" selector="yes">
      |    <name lang="en" n="case" plural="cases"/>
      |    <name lang="ru" n="дело" plural="дела"/>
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
        |    <xi:include href="archive/rgada.xml"/>
        |    <xi:include href="archive/lvia.xml"/>
        |  </by>
        |</store>
        |""".stripMargin,
    "archive/rgada.xml" ->
      """<store xmlns:xi="http://www.w3.org/2001/XInclude">
        |  <name lang="ru" n="РГАДА"/>
        |  <by selector="category">
        |    <xi:include href="rgada/category/VII.xml"/>
        |  </by>
        |</store>
        |""".stripMargin,
    "archive/rgada/category/VII.xml" ->
      """<store n="VII" xmlns:xi="http://www.w3.org/2001/XInclude">
        |  <by selector="inventory">
        |    <xi:include href="VII/inventory/2.xml"/>
        |  </by>
        |</store>
        |""".stripMargin,
    "archive/rgada/category/VII/inventory/2.xml" ->
      """<store n="2" xmlns:xi="http://www.w3.org/2001/XInclude">
        |  <by selector="case">
        |    <xi:include href="2/case/3140.xml"/>
        |  </by>
        |</store>
        |""".stripMargin,
    "archive/rgada/category/VII/inventory/2/case/3140.xml" ->
      """<collection n="3140">
        |  <title>Дело 1834 года</title>
        |</collection>
        |""".stripMargin,
    "archive/rgada/category/VII/inventory/2/case/3140/003.xml" ->
      """<TEI>
        |  <teiHeader><fileDesc><titleStmt><title>t</title></titleStmt></fileDesc></teiHeader>
        |  <text><body>
        |    <p>
        |      <persName ref="alter-rebbe">Без даты</persName>
        |      <persName ref="clash">Клэш в деле</persName>
        |    </p>
        |  </body></text>
        |</TEI>
        |""".stripMargin,
    "archive/lvia.xml" ->
      """<store xmlns:xi="http://www.w3.org/2001/XInclude">
        |  <name lang="ru" n="LVIA"/>
        |  <by selector="division">
        |    <xi:include href="lvia/division/obshchij.xml"/>
        |  </by>
        |</store>
        |""".stripMargin,
    "archive/lvia/division/obshchij.xml" ->
      """<store xmlns:xi="http://www.w3.org/2001/XInclude">
        |  <name lang="ru" n="общий"/>
        |  <by selector="inventory">
        |    <xi:include href="obshchij/inventory/1824.xml"/>
        |  </by>
        |</store>
        |""".stripMargin,
    "archive/lvia/division/obshchij/inventory/1824.xml" ->
      """<store n="1824" xmlns:xi="http://www.w3.org/2001/XInclude">
        |  <by selector="case">
        |    <xi:include href="1824/case/29.xml"/>
        |  </by>
        |</store>
        |""".stripMargin,
    "archive/lvia/division/obshchij/inventory/1824/case/29.xml" ->
      """<collection n="29">
        |  <title>Дело</title>
        |</collection>
        |""".stripMargin,
    "archive/lvia/division/obshchij/inventory/1824/case/29/004.xml" ->
      """<TEI>
        |  <teiHeader>
        |    <fileDesc><titleStmt>
        |      <title>t</title>
        |      <author><persName ref="vk">Автор ВК</persName></author>
        |      <editor role="transcriber"><persName ref="vk">Не должен попасть</persName></editor>
        |      <editor role="translator"><persName ref="vk">Тоже нет</persName></editor>
        |      <editor role="transcriber translator"><persName ref="vk">Смешанная роль</persName></editor>
        |    </titleStmt></fileDesc>
        |    <profileDesc>
        |      <abstract><persName ref="alter-rebbe">До листа</persName></abstract>
        |      <creation><date when="1798-08-11"/></creation>
        |    </profileDesc>
        |  </teiHeader>
        |  <text xml:lang="en"><body>
        |    <pb n="004-1"/>
        |    <p>
        |      <persName ref="alter-rebbe">Шнееръ</persName>
        |      <persName ref="alter-rebbe">Шнееръ</persName>
        |      <persName ref="alter-rebbe">Шнеура Залмана</persName>
        |      <persName ref="alter-rebbe">Шнееръ   Залмана</persName>
        |      <persName ref="alter-rebbe">   </persName>
        |    </p>
        |    <pb n="006-2"/>
        |    <p><persName ref="alter-rebbe">На втором</persName></p>
        |  </body></text>
        |</TEI>
        |""".stripMargin,
    "archive/lvia/division/obshchij/inventory/1824/case/29/004-ru.xml" ->
      """<TEI>
        |  <teiHeader><fileDesc><titleStmt><title>ru</title></titleStmt></fileDesc></teiHeader>
        |  <text xml:lang="ru"><body>
        |    <pb n="004-1"/>
        |    <p><persName ref="alter-rebbe">Перевод того же</persName></p>
        |    <pb n="009-1"/>
        |    <p><persName ref="alter-rebbe">Только перевод</persName></p>
        |  </body></text>
        |</TEI>
        |""".stripMargin,
    "archive/lvia/division/obshchij/inventory/1824/case/29/004+reg.xml" ->
      """<TEI>
        |  <teiHeader><fileDesc><titleStmt><title>reg</title></titleStmt></fileDesc></teiHeader>
        |  <text xml:lang="en"><body>
        |    <p><persName ref="plain">Чтение</persName></p>
        |  </body></text>
        |</TEI>
        |""".stripMargin,
    "loose.xml" ->
      """<TEI>
        |  <teiHeader><fileDesc><titleStmt><title>loose</title></titleStmt></fileDesc></teiHeader>
        |  <text><body><p><persName ref="alter-rebbe">Вне дела</persName></p></body></text>
        |</TEI>
        |""".stripMargin,
    "clash.md" ->
      """---
        |title: clash
        |---
        |Заметка clash.
        |""".stripMargin,
    "note/name-lists.md" ->
      """---
        |title: Списки имён
        |---
        |Заметка.
        |""".stripMargin,
    "name.xml" ->
      """<entityLists>
        |  <title>Имена</title>
        |  <ptr target="/note/name-lists.html"/>
        |  <listPerson n="jews" role="jew"><title>Жиды</title></listPerson>
        |  <listPerson n="officials" role="official"><title>Начальство</title></listPerson>
        |  <listPerson n="unknown"><title>Неизвестно кто</title></listPerson>
        |  <listPerson n="transcribers" role="transcriber"><title>Расшифровщики</title></listPerson>
        |  <listPlace n="places"><title>Места</title></listPlace>
        |  <listOrg n="organizations"><title>Организации</title></listOrg>
        |</entityLists>
        |""".stripMargin,
    "name/aaron.xml" ->
      """<person role="jew">
        |  <persName>Аарон</persName>
        |</person>
        |""".stripMargin,
    "name/alter-rebbe.xml" ->
      """<person role="jew">
        |  <persName>Залман Борухович</persName>
        |</person>
        |""".stripMargin,
    "name/clash.xml" ->
      """<person role="jew">
        |  <persName>Клэш</persName>
        |</person>
        |""".stripMargin,
    "name/official.xml" ->
      """<person role="official">
        |  <persName>Чиновник</persName>
        |</person>
        |""".stripMargin,
    "name/plain.xml" ->
      """<person>
        |  <persName>Никто</persName>
        |</person>
        |""".stripMargin,
    "name/vk.xml" ->
      """<person role="transcriber">
        |  <persName>ВК</persName>
        |</person>
        |""".stripMargin,
    "name/minsk.xml" ->
      """<place>
        |  <placeName>Минск</placeName>
        |</place>
        |""".stripMargin,
    "name/obshchina.xml" ->
      """<org>
        |  <orgName>Община</orgName>
        |</org>
        |""".stripMargin
  )

  private val onePerson: Map[String, String] = Map(
    "_site_config.yml" ->
      """title: Only
        |description: One list
        |url: http://lists.test
        |author: Test
        |email: test@lists.test
        |lang: ru
        |""".stripMargin,
    "index.md" -> "Home.\n",
    "only.xml" ->
      """<entityLists>
        |  <title>Only</title>
        |  <listPerson n="solo"><title>Один</title></listPerson>
        |  <listPlace n="cities"><title>Cities</title></listPlace>
        |</entityLists>
        |""".stripMargin,
    "only/person.xml" ->
      """<person>
        |  <persName>Один человек</persName>
        |</person>
        |""".stripMargin
  )

  private def withSite(
    extra: Map[String, String],
    repository: Boolean = false
  )(body: (Site, File) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-mentions")
    try
      val dir: File = path.toFile
      extra.foreach: (relative, content) =>
        Files.write(File(dir, relative), content)
      if repository then
        val jgit: JGit = JGit.init().setDirectory(dir).call()
        try
          val ident: PersonIdent = PersonIdent("Test", "test@lists.test")
          jgit.add().addFilepattern(".").call()
          jgit.commit().setMessage("init").setAuthor(ident).setCommitter(ident).setSign(false).call()
        finally
          jgit.close()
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
    Files.read(File(target, relative)).replaceAll("\\s+", " ").replace("= ", "=")

  private def raw(target: File, relative: String): String =
    Files.read(File(target, relative))

  /** No repository: the number `1`, then `url`. `commit` and `date` are absent, not null. */
  private def assertNoPublicationMark(json: String): Unit =
    assert(json.startsWith("""{"format":1,"url":"""), json)
    assert(!json.contains("\"commit\""), json)
    assert(!json.contains("\"date\""), json)

  private def tei(site: Site, fileName: String): Page =
    val found: Seq[Page] = site.pages.pages.filter: page =>
      page.sourcePath.exists(_.fileName == fileName) && page.doc.exists(_.publishesTei)
    assert(found.length == 1, found.map(_.path))
    found.head

  private def collection(site: Site, fileName: String): Page =
    val found: Seq[Page] = site.pages.pages.filter: page =>
      page.sourcePath.exists(_.fileName == fileName) && page.store.exists(_.isCollection)
    assert(found.length == 1, found.map(_.path))
    found.head

  private def linkTags(page: String): Seq[String] =
    page.split("<link").drop(1).toSeq.map: part =>
      val end: Int = part.indexOf('>')
      if end < 0 then part else part.take(end)

  private def jsonLinks(page: String): Seq[String] =
    linkTags(page).filter(_.contains("application/json"))

  private def ldScripts(page: String): Seq[String] =
    val marker: String = "application/ld+json"
    def loop(from: Int, acc: List[String]): List[String] =
      val at: Int = page.indexOf(marker, from)
      if at < 0 then acc.reverse
      else
        val start: Int = page.indexOf('>', at)
        val end: Int = page.indexOf("</script>", start)
        if start < 0 || end < 0 then acc.reverse
        else loop(end + "</script>".length, page.substring(start + 1, end) :: acc)
    loop(0, Nil)

  /** The person object, so a case URL that another person repeats is not the one under test. */
  private def objectAt(json: String, key: String): String =
    val marker: String = s""""$key":"""
    val at: Int = json.indexOf(marker)
    assert(at >= 0, key)
    val from: Int = json.indexOf('{', at + marker.length)
    assert(from >= 0, json)
    takeObject(json.substring(from))

  private def takeObject(text: String): String =
    def loop(rest: String, depth: Int, acc: String): String =
      if rest.isEmpty then acc
      else if rest.head == '"' && depth > 0 then
        val (literal, after) = takeString(rest)
        loop(after, depth, acc + literal)
      else
        val next: Int = rest.head match
          case '{' => depth + 1
          case '}' => depth - 1
          case _ => depth
        val taken: String = acc + rest.head
        if depth > 0 && next == 0 then taken
        else loop(rest.tail, next, taken)
    loop(text, 0, "")

  private def takeString(text: String): (String, String) =
    def loop(rest: String, acc: String): (String, String) = rest.head match
      case '\\' => loop(rest.drop(2), acc + rest.take(2))
      case '"' => (acc + "\"", rest.tail)
      case _ => loop(rest.tail, acc + rest.head)
    val (body, after) = loop(text.tail, "")
    ("\"" + body, after)

  private def parse(xml: String): Xml.Element = XmlParser.parseXml(xml).toOption.get

  test("a person list writes mentions json from the raw TEI") {
    withSite(files): (site, target) =>
      val catalog: Page = site.pages.pages.find(page =>
        page.doc.exists(_.asEntityLists.isDefined) && page.sourcePath.exists(_.fileName == "name")
      ).get
      val index = catalog.doc.flatMap(_.asEntityLists).get.index
      val kept = EntityLists.kept(index, site.pages.pages)
      assert(kept.count(_._1.kind == EntityKind.Person) == 4)
      kept.foreach: (spec, _) =>
        val relative: String = EntityLists.listPath(catalog, spec).withExtension("json").toString.stripPrefix("/")
        val written: File = File(target, relative)
        if spec.kind == EntityKind.Person then assert(written.isFile, relative)
        else assert(!written.exists, relative)
      assert(File(target, "name/jews.json").isFile)
      assert(File(target, "name/officials.json").isFile)
      assert(File(target, "name/unknown.json").isFile)
      assert(File(target, "name/transcribers.json").isFile)
      assert(!File(target, "name/places.json").exists)
      assert(!File(target, "name/organizations.json").exists)

      val jews: String = raw(target, "name/jews.json")
      val noteUrl: String = "http://archive.test/note/name-lists.html"
      assert(jews.startsWith(
        s"""{"format":1,"url":"http://archive.test/name/jews.json","describedBy":"$noteUrl","persons":"""
      ), jews)
      assertNoPublicationMark(jews)
      val listHtml: String = raw(target, "name/jews.html")
      val ids: Seq[String] = Seq("aaron", "alter-rebbe", "clash")
      assert(ids.forall(id => listHtml.contains(s"/name/$id.html")), listHtml)
      assert(ids.forall(id => jews.contains(s""""$id":""")), jews)
      assert(
        ids.sortBy(id => listHtml.indexOf(s"/name/$id.html")) ==
          ids.sortBy(id => jews.indexOf(s""""$id":""""))
      )
      assert(jews.contains(
        """"aaron":{"name":"Аарон","url":"http://archive.test/name/aaron.html","cases":[]}"""
      ), jews)

      val rebbe: String = objectAt(jews, "alter-rebbe")
      val doc004: Page = tei(site, "004")
      val doc003: Page = tei(site, "003")
      val docRu: Page = tei(site, "004-ru")
      val loose: Page = tei(site, "loose")
      val case3140: Page = collection(site, "3140")
      val case29: Page = collection(site, "29")
      val url004: String = Seo.canonical(doc004)
      val pre: String =
        s"""{"forms":["До листа"],"url":${Json.string(url004)},"year":"1798-08-11"}"""
      val first: String =
        s"""{"n":"004-1","forms":["Шнееръ","Шнеура Залмана","Шнееръ Залмана"],"url":${Json.string(s"$url004#p004-1")},"year":"1798-08-11"}"""
      val second: String =
        s"""{"n":"006-2","forms":["На втором"],"url":${Json.string(s"$url004#p006-2")},"year":"1798-08-11"}"""
      assert(rebbe.indexOf(pre) >= 0, rebbe)
      assert(rebbe.indexOf(pre) < rebbe.indexOf(first), rebbe)
      assert(rebbe.indexOf(first) < rebbe.indexOf(second), rebbe)
      assert(!pre.contains("#"))
      val undated: String =
        s"""{"forms":["Без даты"],"url":${Json.string(Seo.canonical(doc003))}}"""
      assert(rebbe.contains(undated), rebbe)
      val translated: String =
        s"""{"n":"009-1","forms":["Только перевод"],"url":${Json.string(s"${Seo.canonical(docRu)}#p009-1")}}"""
      assert(rebbe.contains(translated), rebbe)
      assert(rebbe.indexOf(second) < rebbe.indexOf(translated), rebbe)
      assert(!rebbe.contains(s"${Seo.canonical(docRu)}#p004-1"), rebbe)
      assert(!rebbe.contains("Перевод того же"), rebbe)
      assert(!jews.contains("Чтение"), jews)
      assert(!jews.contains("+reg"), jews)
      assert(!jews.contains("1834"), jews)
      assert(!jews.contains("VII-2-3140"), jews)
      assert(!jews.contains(""""year":"1824""""), jews)
      val rgadaSelectors: String =
        """[{"selector":"archive","name":"РГАДА"},{"selector":"category","name":"VII"},{"selector":"inventory","name":"2"},{"selector":"case","name":"3140"}]"""
      val lviaSelectors: String =
        """[{"selector":"archive","name":"LVIA"},{"selector":"division","name":"общий"},{"selector":"inventory","name":"1824"},{"selector":"case","name":"29"}]"""
      assert(rebbe.contains(s""""selectors":$rgadaSelectors"""), rebbe)
      assert(rebbe.contains(s""""selectors":$lviaSelectors"""), rebbe)
      assert(!rgadaSelectors.contains(""""selector":"fund""""))
      assert(rebbe.contains(s""""address":${Json.string(PageHeader.collectionAddress(case3140))}"""), rebbe)
      assert(rebbe.contains(s""""address":${Json.string(PageHeader.collectionAddress(case29))}"""), rebbe)
      val looseCase: String =
        s"""{"pages":[{"forms":["Вне дела"],"url":${Json.string(Seo.canonical(loose))}}]}"""
      assert(rebbe.contains(looseCase), rebbe)
      val roots: Seq[Page] = site.pages.pages.filter(StoreIndexes.isRootStore)
      assert(roots.length == 1, roots.map(_.path))
      val under: Seq[String] = StoreIndexes.collectionsUnder(roots.head).map(Seo.canonical)
      val rgadaUrl: String = Seo.canonical(case3140)
      val lviaUrl: String = Seo.canonical(case29)
      assert(under.filter(url => url == rgadaUrl || url == lviaUrl) == Seq(rgadaUrl, lviaUrl), under)
      assert(rebbe.indexOf(rgadaUrl) < rebbe.indexOf(lviaUrl), rebbe)
      assert(rebbe.indexOf(lviaUrl) < rebbe.indexOf(Seo.canonical(loose)), rebbe)

      val clash: String = objectAt(jews, "clash")
      assert(clash.contains("http://archive.test/name/clash.html"), clash)
      assert(!clash.contains("http://archive.test/clash.html"), clash)
      assert(clash.contains("Клэш в деле"), clash)
      assert(!clash.contains(""""cases":[]"""), clash)

      val officials: String = raw(target, "name/officials.json")
      assertNoPublicationMark(officials)
      assert(officials.contains(
        """"official":{"name":"Чиновник","url":"http://archive.test/name/official.html","cases":[]}"""
      ), officials)
      assert(officials.contains(s""""describedBy":"$noteUrl""""), officials)
      val unknown: String = raw(target, "name/unknown.json")
      assertNoPublicationMark(unknown)
      assert(unknown.contains(""""cases":[]"""), unknown)
      assert(!unknown.contains("Чтение"), unknown)
      val transcribers: String = raw(target, "name/transcribers.json")
      assertNoPublicationMark(transcribers)
      val credit: String =
        s"""{"forms":["Автор ВК","Смешанная роль"],"url":${Json.string(url004)},"year":"1798-08-11"}"""
      assert(transcribers.contains(credit), transcribers)
      assert(transcribers.contains(""""vk":"""), transcribers)
      assert(!transcribers.contains("Не должен попасть"), transcribers)
      assert(!transcribers.contains("Тоже нет"), transcribers)

      val catalogHtml: String = html(target, "name/index.html")
      val heads: Seq[String] = jsonLinks(catalogHtml)
      val expectedHeads: Seq[(String, String)] = Seq(
        "jews" -> "Жиды",
        "officials" -> "Начальство",
        "unknown" -> "Неизвестно кто",
        "transcribers" -> "Расшифровщики"
      )
      assert(heads.length == 4, catalogHtml)
      expectedHeads.zip(heads).foreach: (pair, tag) =>
        val (id, title) = pair
        assert(tag.contains("alternate"), tag)
        assert(tag.contains(title), tag)
        assert(tag.contains(s"http://archive.test/name/$id.json"), tag)
      val described: Seq[String] = linkTags(catalogHtml).filter(_.contains("describedby"))
      assert(described.length == 1, catalogHtml)
      assert(described.head.contains(noteUrl), described.head)
      assert(!catalogHtml.contains("""class="mentions-files""""), catalogHtml)
      assert(!catalogHtml.contains("Упоминания: Жиды"), catalogHtml)
      assert(!catalogHtml.contains("О файле упоминаний"), catalogHtml)
      assert(!catalogHtml.contains("""href="/name/jews.json""""), catalogHtml)
      assert(!catalogHtml.contains("""href="/note/name-lists.html""""), catalogHtml)
      assert(ldScripts(catalogHtml).forall(!_.contains("jews.json")), catalogHtml)

      val listPage: String = html(target, "name/jews.html")
      val listLinks: Seq[String] = jsonLinks(listPage)
      assert(listLinks.length == 1, listPage)
      assert(listLinks.head.contains("http://archive.test/name/jews.json"), listLinks.head)
      assert(listLinks.head.contains("Жиды"), listLinks.head)
      assert(linkTags(listPage).count(_.contains("describedby")) == 1, listPage)
      assert(!listPage.contains("""class="mentions-files""""), listPage)
      assert(!listPage.contains("О файле упоминаний"), listPage)
      assert(ldScripts(listPage).forall(!_.contains("jews.json")), listPage)

      Seq("name/alter-rebbe.html", "name/places.html", "name/organizations.html").foreach: relative =>
        val page: String = html(target, relative)
        assert(jsonLinks(page).isEmpty, page)
        assert(!page.contains("describedby"), page)
        assert(!page.contains("mentions-files"), page)
      val document: String = html(target, doc004.publishedPath.toString.stripPrefix("/"))
      assert(jsonLinks(document).isEmpty, document)
      // A scan anchor carries `aria-describedby`. The mentions link is `rel` on `<link>`.
      assert(linkTags(document).forall(tag => !tag.contains("describedby")), document)
      assert(!document.contains("mentions-files"), document)
      assert(ldScripts(document).forall(!_.contains("jews.json")), document)
  }

  test("one person list writes json and no list page, and no ptr omits the note") {
    withSite(onePerson): (_, target) =>
      assert(File(target, "only/solo.json").isFile)
      assert(!File(target, "only/solo.html").exists)
      assert(!File(target, "only/cities.json").exists)
      val page: String = html(target, "only/index.html")
      val links: Seq[String] = jsonLinks(page)
      assert(links.length == 1, page)
      assert(links.head.contains("alternate"), links.head)
      assert(links.head.contains("Один"), links.head)
      assert(links.head.contains("http://lists.test/only/solo.json"), links.head)
      assert(!page.contains("describedby"), page)
      assert(!page.contains("О файле упоминаний"), page)
      assert(!page.contains("""href="/only/solo.json""""), page)
      val json: String = raw(target, "only/solo.json")
      assertNoPublicationMark(json)
      assert(!json.contains("describedBy"), json)
      assert(json.startsWith("""{"format":1,"url":"http://lists.test/only/solo.json","persons":"""), json)
  }

  test("a repository stamps the one-person list with format, commit, and date") {
    withSite(onePerson, repository = true): (site, target) =>
      val head = site.git.head.get
      val json: String = raw(target, "only/solo.json")
      val date: String = site.publishedWhen(head.time)
      assert(head.sha.matches("[0-9a-f]{40}"), head.sha)
      assert(json.startsWith(
        s"""{"format":1,"commit":${Json.string(head.sha)},"date":${Json.string(date)},"url":"http://lists.test/only/solo.json","persons":"""
      ), json)
      assert(json.contains(""""format":1"""), json)
      assert(!json.contains(""""format":"1""""), json)
      assert(json.contains(s""""commit":${Json.string(head.sha)}"""), json)
      assert(json.contains(s""""date":${Json.string(date)}"""), json)
      assert(json.contains(
        """"person":{"name":"Один человек","url":"http://lists.test/only/person.html","cases":[]}"""
      ), json)
      assert(!File(target, "name/places.json").exists)
      assert(!File(target, "only/cities.json").exists)
  }

  test("an unresolved ptr is an error and omits the note") {
    withSite(Map(
      "_site_config.yml" ->
        """title: Missing
          |description: Unresolved ptr
          |url: http://missing.test
          |author: Test
          |email: test@missing.test
          |lang: ru
          |""".stripMargin,
      "index.md" -> "Home.\n",
      "bad.xml" ->
        """<entityLists>
          |  <title>Bad</title>
          |  <ptr target="/missing.html"/>
          |  <listPerson n="solo"><title>Один</title></listPerson>
          |</entityLists>
          |""".stripMargin,
      "bad/p.xml" ->
        """<person>
          |  <persName>Петр</persName>
          |</person>
          |""".stripMargin
    )): (_, target) =>
      val errors: String = html(target, "errors.html")
      assert(errors.contains("""id="unresolved""""), errors)
      assert(errors.split("unresolved mentions note '/missing.html'").length - 1 == 1, errors)
      val page: String = html(target, "bad/index.html")
      assert(!page.contains("describedby"), page)
      assert(!page.contains("О файле упоминаний"), page)
      val json: String = raw(target, "bad/solo.json")
      assertNoPublicationMark(json)
      assert(!json.contains("describedBy"), json)
  }

  test("a child ref beside @ref fails decode and one ptr is kept") {
    val ok: String =
      """<entityLists xmlns="http://www.tei-c.org/ns/1.0" ref="name" plural="yes">
        |  <ptr target="/note/name-lists.html"/>
        |  <listPerson n="jews"><title>Жиды</title></listPerson>
        |</entityLists>""".stripMargin
    val index: EntityListSpec.Index = EntityListSpec.harvest(parse(ok)).get
    assert(index.ref.contains("name"))
    assert(index.plural)
    assert(index.describedBy.exists(_.get("target").contains("/note/name-lists.html")))
    val encoded: Xml.Element = EntityListSpec.Index.codec.encode(index.copy(describedBy = None))
    assert(!encoded.childElements.exists(_.isNamed("ptr")))

    val child: String =
      """<entityLists ref="name">
        |  <ref target="x"/>
        |  <listPerson n="a"><title>A</title></listPerson>
        |</entityLists>""".stripMargin
    val childError: XmlError = intercept[XmlError](EntityListSpec.harvest(parse(child)))
    assert(childError.getMessage.contains("Unparsed elements"), childError.getMessage)
    assert(childError.getMessage.contains("ref"), childError.getMessage)

    val second: String =
      """<entityLists>
        |  <ptr target="/a.html"/>
        |  <ptr target="/b.html"/>
        |  <listPerson n="a"><title>A</title></listPerson>
        |</entityLists>""".stripMargin
    val secondError: XmlError = intercept[XmlError](EntityListSpec.harvest(parse(second)))
    assert(secondError.getMessage.contains("Unparsed elements"), secondError.getMessage)
    assert(secondError.getMessage.contains("ptr"), secondError.getMessage)
  }
