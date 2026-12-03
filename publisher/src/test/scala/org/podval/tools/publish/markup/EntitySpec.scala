package org.podval.tools.publish.markup

import org.eclipse.jgit.api.{Git as JGit}
import org.eclipse.jgit.lib.PersonIdent
import org.podval.tools.publish.page.Page
import org.podval.tools.publish.site.{Path, Site, SiteOptions}
import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class EntitySpec extends AnyFunSuite:
  private def resolve(ref: String, kind: Option[LinkKind], from: Page): Option[Link] =
    from.site.pages.resolve(ref, kind, from)

  private val siteConfig: String =
    """title: Entity Fixture
      |description: Entity ref tests
      |url: http://entity.test
      |author: Test
      |email: test@entity.test
      |lang: ru
      |""".stripMargin

  private val defaultFiles: Map[String, String] = Map(
    "_site_config.yml" -> siteConfig,
    "index.md" ->
      """---
        |title: Home
        |---
        |See [[кагал]].
        |""".stripMargin,
    "notes.md" ->
      """---
        |title: alter-rebbe
        |---
        |A note.
        |""".stripMargin,
    "doc.xml" ->
      """<TEI>
        |  <teiHeader><fileDesc><titleStmt><title>Entities</title></titleStmt></fileDesc></teiHeader>
        |  <text><body><p>
        |    See <persName ref="alter-rebbe">the Rebbe</persName>
        |    in <placeName ref="Вильна">Vilna</placeName>
        |    and <orgName ref="кагал">the kahal</orgName>.
        |    Bad kind <persName ref="Вильна">wrong</persName>.
        |    Missing <persName ref="nobody">x</persName>.
        |    Title <persName ref="Zalman">z</persName>.
        |    File <persName ref="ab">ab person</persName>
        |    and <placeName ref="ab">ab place</placeName>.
        |    Bare <persName>not a link</persName>.
        |  </p></body></text>
        |</TEI>
        |""".stripMargin,
    "people/alter-rebbe.xml" ->
      """<person>
        |  <persName>Залман Борухович</persName>
        |  <p>founder</p>
        |</person>
        |""".stripMargin,
    "people/ab.xml" ->
      """<person>
        |  <persName>Zalman</persName>
        |</person>
        |""".stripMargin,
    "places/Вильна.xml" ->
      """<place>
        |  <placeName>Вильна</placeName>
        |</place>
        |""".stripMargin,
    "places/ab.xml" ->
      """<place>
        |  <placeName>Somewhere</placeName>
        |</place>
        |""".stripMargin,
    "orgs/кагал.xml" ->
      """<org>
        |  <orgName>кагал</orgName>
        |</org>
        |""".stripMargin
  )

  private def withSite(
    extra: Map[String, String] = Map.empty
  )(body: (Site, File) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-entities")
    try
      val dir: File = path.toFile
      (defaultFiles ++ extra).foreach: (relative, content) =>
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

  private def pageNamed(site: Site, name: String): Page =
    site.pages.pages.find(page => page.title == name || page.titleFromPath == name).get

  private def html(target: File, relative: String): String =
    val file: File = File(target, relative)
    assert(file.isFile, s"missing $relative under $target")
    Files.read(file).replaceAll("\\s+", " ").replace("= ", "=")

  test("resolves entity refs by kind and filename") {
    withSite(): (site, target) =>
      val from: Page = pageNamed(site, "Entities")
      val person: Link = resolve("alter-rebbe", Some(LinkKind.Entity(EntityKind.Person)), from).get
      assert(person.url == "/people/alter-rebbe.html")
      val place: Link = resolve("Вильна", Some(LinkKind.Entity(EntityKind.Place)), from).get
      assert(place.url == "/places/Вильна.html")
      val org: Link = resolve("кагал", Some(LinkKind.Entity(EntityKind.Organization)), from).get
      assert(org.url == "/orgs/кагал.html")

      val page: String = html(target, "doc.html")
      assert(page.contains("""href="/people/alter-rebbe.html""""), page)
      assert(page.contains("""href="/places/Вильна.html""""), page)
      assert(page.contains("""href="/orgs/кагал.html""""), page)
      assert(File(target, "people/alter-rebbe.html").isFile)
      assert(File(target, "places/Вильна.html").isFile)
      assert(File(target, "orgs/кагал.html").isFile)
  }

  test("kind mismatch, missing id, and displayed name do not resolve") {
    withSite(): (site, target) =>
      val from: Page = pageNamed(site, "Entities")
      assert(resolve("Вильна", Some(LinkKind.Entity(EntityKind.Person)), from).isEmpty)
      assert(resolve("nobody", Some(LinkKind.Entity(EntityKind.Person)), from).isEmpty)
      assert(resolve("Zalman", Some(LinkKind.Entity(EntityKind.Person)), from).isEmpty)
      assert(resolve("alter-rebbe", None, from).nonEmpty)

      val page: String = html(target, "doc.html")
      assert(page.contains("unresolved-link"), page)
      val errors: String = html(target, "errors.html")
      assert(errors.contains("unresolved"), errors)
      assert(errors.contains("Вильна"), errors)
      assert(errors.contains("nobody"), errors)
      assert(errors.contains("Zalman"), errors)
  }

  test("same filename different kinds") {
    withSite(): (site, _) =>
      val from: Page = pageNamed(site, "Entities")
      val person: Link = resolve("ab", Some(LinkKind.Entity(EntityKind.Person)), from).get
      assert(person.url == "/people/ab.html")
      val place: Link = resolve("ab", Some(LinkKind.Entity(EntityKind.Place)), from).get
      assert(place.url == "/places/ab.html")
  }

  test("markdown page with the same title does not steal a person ref") {
    withSite(): (site, target) =>
      val from: Page = pageNamed(site, "Entities")
      val person: Link = resolve("alter-rebbe", Some(LinkKind.Entity(EntityKind.Person)), from).get
      assert(person.url == "/people/alter-rebbe.html")
      val page: String = html(target, "doc.html")
      assert(page.contains("""href="/people/alter-rebbe.html""""), page)
      assert(!page.contains("""href="/notes.html""""), page)
  }

  test("collector header resolves entity refs in store titles") {
    withSite(Map(
      "col.xml" ->
        """<collection n="29">
          |  <title>About <persName ref="alter-rebbe">the Rebbe</persName></title>
          |</collection>
          |""".stripMargin,
      "col/001.md" -> "body\n"
    )): (_, target) =>
      val index: String = html(target, "col/index.html")
      assert(index.contains("""href="/people/alter-rebbe.html""""), index)
      val doc: String = html(target, "col/001.html")
      assert(doc.contains("""class="page-header""""), doc)
      assert(!doc.contains("store-header"), doc)
      assert(doc.contains("""<h1 class="page-title">001</h1>"""), doc)
      val pathAt: Int = doc.indexOf("""class="page-path"""")
      assert(pathAt >= 0, doc)
      val span: String = doc.substring(pathAt, doc.indexOf("</span>", pathAt))
      assert(!span.contains("href="), span)
      assert(!doc.contains("""href="/col/index.html""""), doc)
      assert(!doc.contains("""href="/people/alter-rebbe.html""""), doc)
      assert(!doc.contains("""class="store-current""""), doc)
      assert(!doc.contains("документ 001"), doc)
      assert(!doc.contains("<tei-head>документ"), doc)
      assert(index.contains("""class="store-current""""), index)
  }

  test("collection document header table from teiHeader") {
    val config: String =
      """title: Entity Fixture
        |description: Entity ref tests
        |url: http://entity.test
        |author: Test
        |email: test@entity.test
        |lang: ru
        |facsimiles-url: https://facsimiles.example/bucket/
        |attribution:
        |  name: the Open Torah Project
        |  url: www.opentorah.org
        |license:
        |  name: CC BY 4.0
        |  link: https://creativecommons.org/licenses/by/4.0/
        |""".stripMargin
    withSite(Map(
      "_site_config.yml" -> config,
      "col.xml" ->
        """<collection n="1"><title>C</title></collection>""".stripMargin,
      "col/003.xml" ->
        """<TEI xmlns="http://www.tei-c.org/ns/1.0">
          |  <teiHeader>
          |    <fileDesc><titleStmt>
          |      <author><persName ref="alter-rebbe">the Rebbe</persName></author>
          |      <editor role="transcriber"><persName ref="ab">A</persName></editor>
          |      <editor role="translator"><persName>Переводчик</persName></editor>
          |    </titleStmt></fileDesc>
          |    <profileDesc>
          |      <abstract>A description of <persName ref="alter-rebbe">him</persName>.</abstract>
          |      <creation><date when="1798-08-11">11 августа 1798</date></creation>
          |      <correspDesc><correspAction><persName role="addressee" ref="ab">Someone</persName></correspAction></correspDesc>
          |    </profileDesc>
          |  </teiHeader>
          |  <text xml:lang="ru"><body><p>hello</p></body></text>
          |</TEI>
          |""".stripMargin
    )): (_, target) =>
      val doc: String = html(target, "col/003.html")
      assert(doc.contains("document-header"), doc)
      assert(doc.contains("Описание"), doc)
      assert(doc.contains("1798-08-11"), doc)
      assert(doc.contains("""class="date-ref""""), doc)
      assert(doc.contains("Григорианский"), doc)
      assert(doc.contains("1798 август 11"), doc)
      assert(!doc.contains("Julian"), doc)
      assert(doc.contains("Кто"), doc)
      assert(doc.contains("Кому"), doc)
      assert(doc.contains("Расшифровка"), doc)
      assert(doc.contains("Перевод"), doc)
      assert(doc.contains("Переводчик"), doc)
      assert(doc.contains("""href="/people/alter-rebbe.html""""), doc)
      assert(doc.contains("""href="/people/ab.html""""), doc)
      val post: String = doc.substring(doc.indexOf("page-body"))
      assert(!post.contains("teiHeader"), post)
      assert(post.contains("hello"), post)
      val index: String = html(target, "col/index.html")
      assert(!index.contains("<tei-head>"), index)
      assert(!index.contains("Переводчик"), index)
      assert(!index.contains("003.xml"), index)
      assert(doc.contains("""href="/col/003.xml""""), doc)
      assert(doc.contains("""class="store-path-bar""""), doc)
      assert(!doc.contains("""class="citation-line""""), doc)
      assert(!doc.contains("""class="citation-revision""""), doc)
      assert(doc.contains("http://entity.test/col/003.html"), doc)
      assert(doc.contains("Расшифровка: A"), doc)
      assert(doc.contains(
        "CC BY 4.0, Entity Fixture (http://entity.test), the Open Torah Project (www.opentorah.org)"
      ), doc)
      assert(doc.contains("""class="citation-copy""""), doc)
      assert(doc.contains(">Ссылка<"), doc)
      assert(doc.contains("""title="Копировать ссылку""""), doc)
      val teiAt: Int = doc.indexOf("""class="nav-item page-format page-format-tei"""")
      assert(teiAt >= 0, doc)
      val teiOpen: String = doc.substring(doc.lastIndexOf("<", teiAt), doc.indexOf(">", teiAt) + 1)
      assert(teiOpen.contains("""href="/col/003.xml""""), teiOpen)
      assert(teiOpen.contains("""title="Опубликованный TEI""""), teiOpen)
      assert(!teiOpen.contains("target"), teiOpen)
      assert(doc.substring(doc.indexOf(">", teiAt) + 1).startsWith("TEI</a>"), doc)
      val navAt: Int = doc.indexOf("""class="site-nav"""")
      val siteNav: String = doc.substring(navAt, doc.indexOf("</nav>", navAt))
      assert(siteNav.contains("page-format-tei"), siteNav)
      val linksAt: Int = doc.indexOf("""class="document-links"""")
      val documentLinks: String = doc.substring(linksAt, doc.indexOf("</p>", linksAt))
      assert(!documentLinks.contains("page-format-tei"), documentLinks)
      assert(!documentLinks.contains("Опубликованный TEI"), documentLinks)
      assert(!doc.contains(">Copy<"), doc)
      assert(doc.contains(
        """data-citation="1 / документ 003. CC BY 4.0, Entity Fixture (http://entity.test), the Open Torah Project (www.opentorah.org). http://entity.test/col/003.html. Расшифровка: A. Перевод: Переводчик.""""
      ), doc)
      assert(doc.contains("""name="citation_title" content="1 / документ 003""""), doc)
      assert(doc.contains("""name="citation_public_url" content="http://entity.test/col/003.html""""), doc)
      assert(doc.contains("""name="citation_language" content="ru""""), doc)
      assert(doc.contains("""name="citation_publisher" content="Entity Fixture, the Open Torah Project""""), doc)
      assert(!doc.contains("""name="citation_publisher" content="CC BY"""), doc)
      assert(doc.contains("""name="citation_author" content="the Rebbe""""), doc)
      assert(!doc.contains("""name="citation_author" content="Переводчик""""), doc)
      assert(!doc.contains("""name="citation_author" content="A""""), doc)
      assert(doc.contains("""name="citation_date" content="1798-08-11""""), doc)
      assert(doc.contains("""name="z:itemType" content="document""""), doc)
      assert(doc.contains("""name="z:archiveLocation" content="1 / документ 003""""), doc)
      assert(!doc.contains("citation_journal_title"), doc)
      assert(doc.contains("""name="author" content="the Rebbe""""), doc)
      assert(!doc.contains("""name="author" content="Test""""), doc)
      assert(doc.contains(""""author":{"@type":"Person","name":"the Rebbe"}"""), doc)
      assert(!doc.contains("Git hash"), doc)
      assert(!doc.contains("/blob/"), doc)
      assert(!doc.contains("""class="store-current""""), doc)
      val tei: String = html(target, "col/003.xml")
      assert(tei.contains("<?xml"), tei)
      assert(tei.contains("publicationStmt"), tei)
      assert(tei.contains("http://entity.test"), tei)
      assert(tei.contains("CC BY 4.0"), tei)
      val publisherAt: Int = tei.indexOf("<publisher>")
      val publisher: String = tei.substring(publisherAt, tei.indexOf("</publisher>", publisherAt))
      assert(publisher.contains("<name>Entity Fixture</name>"), publisher)
      assert(publisher.contains("""target="http://entity.test""""), publisher)
      val authorityAt: Int = tei.indexOf("<authority>")
      val authority: String = tei.substring(authorityAt, tei.indexOf("</authority>", authorityAt))
      assert(authority.contains("the Open Torah Project"), authority)
      assert(authority.contains("""target="www.opentorah.org""""), authority)
      assert(!authority.contains("Entity Fixture"), authority)
      assert(tei.contains("sourceDesc"), tei)
      assert(tei.contains("https://facsimiles.example/bucket/"), tei)
      assert(tei.contains("""ident="ru""""), tei)
      assert(!tei.contains("calendarDesc"), tei)
      assert(tei.contains("This published file is generated."), tei)
      assert(tei.contains("The file in git is the source."), tei)
      val revAt: Int = tei.indexOf("<revisionDesc")
      val revEnd: Int = tei.indexOf("</revisionDesc>")
      assert(revAt >= 0 && revEnd > revAt, tei)
      val revision: String = tei.substring(revAt, revEnd)
      assert(!revision.contains("ptr"), revision)
      assert(tei.contains("hello"), tei)
      assert(tei.contains("abstract"), tei)
      assert(!tei.contains("xmlns=\"\""), tei)
  }

  test("a nested TEI file under a collection is a collection document") {
    withSite(Map(
      "_site_config.yml" -> (siteConfig + "named-windows: true\n"),
      "col.xml" ->
        """<collection n="1"><title>C</title></collection>""".stripMargin,
      "col/nest/003.xml" ->
        """<TEI xmlns="http://www.tei-c.org/ns/1.0">
          |  <teiHeader>
          |    <fileDesc><titleStmt><title>003</title></titleStmt></fileDesc>
          |    <profileDesc><abstract>Nested abstract.</abstract></profileDesc>
          |  </teiHeader>
          |  <text xml:lang="ru"><body><p>hello</p></body></text>
          |</TEI>
          |""".stripMargin
    )): (site, target) =>
      val page: Page = site.pages.pages.find(_.publishedPath.toString == "/col/nest/003.html").get
      assert(page.isCollectionDocument)
      assert(page.parent.exists(_.store.isEmpty))
      val doc: String = html(target, "col/nest/003.html")
      assert(doc.contains("document-header"), doc)
      assert(doc.contains("Nested abstract."), doc)
      assert(doc.contains("""data-window-name="textViewer""""), doc)
      val post: String = doc.substring(doc.indexOf("page-body"))
      assert(!post.contains("teiHeader"), post)
      assert(!post.contains("Nested abstract."), post)
      assert(post.contains("hello"), post)
  }

  test("stamped TEI uses the site calendar and keeps profileDesc") {
    withSite(Map(
      "_site_config.yml" -> (siteConfig + "tei-default-calendar: julian\n"),
      "doc.xml" ->
        """<TEI xmlns="http://www.tei-c.org/ns/1.0">
          |  <teiHeader>
          |    <fileDesc><titleStmt><title>Entities</title></titleStmt></fileDesc>
          |    <profileDesc><abstract><p>kept</p></abstract></profileDesc>
          |  </teiHeader>
          |  <text xml:lang="ru"><body><p>hello</p></body></text>
          |</TEI>
          |""".stripMargin
    )): (_, target) =>
      val tei: String = html(target, "doc.xml")
      assert(tei.contains("calendarDesc"), tei)
      assert(tei.contains("Julian calendar"), tei)
      assert(tei.contains("kept"), tei)
      assert(!tei.contains("xmlns=\"\""), tei)
  }

  test("stamped TEI ptr targets the build HEAD when origin is GitHub") {
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-tei-ptr")
    try
      val dir: File = path.toFile
      val jgit: JGit = JGit.init().setDirectory(dir).call()
      try
        val config = jgit.getRepository.getConfig
        config.setString("remote", "origin", "url", "git@github.com:owner/repo.git")
        config.save()
        Files.write(File(dir, "_site_config.yml"),
          """title: Ptr Fixture
            |description: TEI ptr
            |url: http://ptr.test
            |author: Test
            |email: test@ptr.test
            |""".stripMargin
        )
        Files.write(File(dir, "doc.xml"),
          """<TEI xmlns="http://www.tei-c.org/ns/1.0">
            |  <teiHeader>
            |    <fileDesc><titleStmt><title>One</title></titleStmt></fileDesc>
            |  </teiHeader>
            |  <text><body><p>hello</p></body></text>
            |</TEI>
            |""".stripMargin
        )
        val ident: PersonIdent = PersonIdent("Test", "test@ptr.test")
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
      val head = site.git.head.get
      val doc: Page = site.pages.pages.find(_.publishedPath.toString == "/doc.html").get
      val source: String = doc.sourcePath.get.toString
      val url: String = site.git.commitBlobUrl(source).get
      val tei: String = html(target, "doc.xml")
      val revAt: Int = tei.indexOf("<revisionDesc")
      val revEnd: Int = tei.indexOf("</revisionDesc>")
      assert(revAt >= 0 && revEnd > revAt, tei)
      val revision: String = tei.substring(revAt, revEnd)
      assert(revision.contains(s"""target="$url""""), revision)
      assert(revision.contains(s"The file in git is the source (${head.sha})."), revision)
      val stmtAt: Int = tei.indexOf("<publicationStmt")
      val stmtEnd: Int = tei.indexOf("</publicationStmt>")
      assert(stmtAt >= 0 && stmtEnd > stmtAt, tei)
      val stmt: String = tei.substring(stmtAt, stmtEnd)
      assert(stmt.contains(s"""when="${site.publishedWhen(head.time)}""""), stmt)
      assert(!stmt.contains("<hash"), stmt)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
  }

  test("document header omits a line whose value is empty") {
    withSite(Map(
      "col.xml" ->
        """<collection n="1"><title>C</title></collection>""".stripMargin,
      "col/005.xml" ->
        """<TEI>
          |  <teiHeader>
          |    <fileDesc><titleStmt><author>Writer</author></titleStmt></fileDesc>
          |    <profileDesc>
          |      <correspDesc><correspAction>
          |        <persName role="addressee">?</persName>
          |      </correspAction></correspDesc>
          |    </profileDesc>
          |  </teiHeader>
          |  <text xml:lang="ru"><body><p>hello</p></body></text>
          |</TEI>
          |""".stripMargin
    )): (_, target) =>
      val doc: String = html(target, "col/005.html")
      val headerAt: Int = doc.indexOf("document-header")
      val header: String = doc.substring(headerAt, doc.indexOf("</table>", headerAt))
      assert(header.contains("Кто"), header)
      assert(header.contains("Writer"), header)
      assert(header.contains("Кому"), header)
      assert(header.contains(">?</"), header)
      assert(!header.contains("Описание"), header)
      assert(!header.contains("Дата"), header)
      assert(!header.contains("Расшифровка"), header)
  }

  test("header endnotes render on the document-header cells and are not orphans") {
    withSite(Map(
      "col.xml" ->
        """<collection n="1"><title>C</title></collection>""".stripMargin,
      "col/004.xml" ->
        """<TEI>
          |  <teiHeader>
          |    <fileDesc><titleStmt><author>Writer</author></titleStmt></fileDesc>
          |    <profileDesc>
          |      <abstract><p>About <note place="end">abstract remark</note> it.</p></abstract>
          |      <creation><date when="1798-10-07">7 октября 1798<note place="end">dated from 034</note></date></creation>
          |      <correspDesc><correspAction>
          |        <persName role="addressee">Гамалее<note place="end">the governor</note></persName>
          |      </correspAction></correspDesc>
          |    </profileDesc>
          |  </teiHeader>
          |  <text xml:lang="ru"><body><p>body <note place="end">body remark</note></p></body></text>
          |</TEI>
          |""".stripMargin
    )): (_, target) =>
      val doc: String = html(target, "col/004.html")
      val headerAt: Int = doc.indexOf("document-header")
      val postAt: Int = doc.indexOf("page-body")
      assert(headerAt >= 0 && postAt > headerAt, doc)
      val header: String = doc.substring(headerAt, postAt)
      val post: String = doc.substring(postAt)
      assert(header.contains("1798-10-07"), doc)
      assert(header.contains("dated from 034"), doc)
      assert(header.contains("abstract remark"), doc)
      assert(header.contains("the governor"), doc)
      assert(post.contains("body remark"), doc)
      assert(!post.contains("dated from 034"), doc)
      assert(!post.contains("abstract remark"), doc)
      assert(!post.contains("the governor"), doc)
      val index: String = html(target, "col/index.html")
      assert(index.contains("dated from 034"), index)
      assert(index.contains("the governor"), index)
      val errors: String = html(target, "errors.html")
      assert(!errors.contains("orphan footnote"), errors)
  }

  test("wiki link still finds an entity by file name") {
    withSite(): (site, target) =>
      val home: Page = pageNamed(site, "Home")
      val link: Link = resolve("кагал", None, home).get
      assert(link.url == "/orgs/кагал.html")
      val page: String = html(target, "index.html")
      assert(page.contains("""href="/orgs/кагал.html""""), page)
  }

  test("entity page title and h1 are the first name, not the file name") {
    withSite(): (site, target) =>
      val page: Page = site.pages.pages.find(_.path.path == Seq("people", "alter-rebbe")).get
      assert(page.title == "Залман Борухович")
      assert(page.titleFromPath == "alter-rebbe")
      val htmlPage: String = html(target, "people/alter-rebbe.html")
      assert(htmlPage.contains("Залман Борухович | Entity Fixture"), htmlPage)
      assert(htmlPage.contains("""class="page-title""""), htmlPage)
      assert(!htmlPage.contains(">alter-rebbe<"), htmlPage)
      assert(htmlPage.contains("""name="citation_title" content="Залман Борухович""""), htmlPage)
      assert(htmlPage.contains("""name="citation_public_url" content="http://entity.test/people/alter-rebbe.html""""), htmlPage)
      assert(htmlPage.contains("""name="z:itemType" content="webpage""""), htmlPage)
      assert(!htmlPage.contains("z:archiveLocation"), htmlPage)
      assert(!htmlPage.contains("citation_author"), htmlPage)
      assert(!htmlPage.contains("citation_date"), htmlPage)
      assert(!htmlPage.contains("citation_journal_title"), htmlPage)
      assert(!htmlPage.contains("""name="author""""), htmlPage)
  }

  test("name without ref is not a link") {
    withSite(): (_, target) =>
      val page: String = html(target, "doc.html")
      assert(page.contains("<persName"), page)
      assert(page.contains("not a link"), page)
      val person: String = html(target, "people/alter-rebbe.html")
      assert(person.contains("<persName"), person)
      assert(person.contains("Залман Борухович"), person)
      val errors: String = html(target, "errors.html")
      assert(errors.contains("name without @ref"), errors)
      assert(errors.contains("not a link"), errors)
      assert(!errors.contains("name without @ref: Залман Борухович"), errors)
  }

  test("duplicate entity id is recorded and unresolved") {
    withSite(Map(
      "other/alter-rebbe.xml" ->
        """<person>
          |  <persName>Someone else</persName>
          |</person>
          |""".stripMargin
    )): (site, target) =>
      val from: Page = pageNamed(site, "Entities")
      assert(resolve("alter-rebbe", Some(LinkKind.Entity(EntityKind.Person)), from).isEmpty)
      val errors: String = html(target, "errors.html")
      assert(errors.contains("duplicate"), errors)
      assert(errors.contains("person"), errors)
      assert(errors.contains("alter-rebbe"), errors)
  }
