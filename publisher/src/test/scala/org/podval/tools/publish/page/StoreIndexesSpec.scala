package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.store.selector
import org.podval.tools.publish.markup.{IndexLabel, StoreIndex, StoreListing}
import org.podval.tools.publish.path.Path
import org.podval.tools.publish.site.{CollectionAliases, Site, SiteOptions}
import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class StoreIndexesSpec extends AnyFunSuite:
  private val siteConfig: String =
    """title: Archive Fixture
      |description: root store indexes
      |domain: archive.test
      |author: Test
      |email: test@archive.test
      |lang: ru
      |header-pages:
      |  - names.md
      |  - archive-collections
      |  - about.md
      |home: /archive-index.html
      |""".stripMargin

  private def withSite(extra: Map[String, String] = Map.empty)(body: (Site, File) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-store-indexes")
    try
      val dir: File = path.toFile
      (files ++ extra).foreach: (relative, content) =>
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

  private val refConfig: String =
    """title: Ref Fixture
      |description: ref
      |domain: ref.test
      |author: Test
      |email: test@ref.test
      |lang: ru
      |""".stripMargin

  private def openSite(written: Map[String, String])(body: Site => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-store-ref")
    try
      val dir: File = path.toFile
      written.foreach: (relative, content) =>
        Files.write(File(dir, relative), content)
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(File(dir, "_site").getAbsolutePath),
        treatErrorsAsWarnings = true,
        logLevel = Level.WARN
      ))
      body(site)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))

  private def html(target: File, relative: String): String =
    Files.read(File(target, relative)).replaceAll("\\s+", " ").replace("= ", "=")

  private def badLabelItems(errors: String): Seq[String] =
    val start: Int = errors.indexOf("""id="bad-label"""")
    assert(start >= 0, errors)
    val ul: Int = errors.indexOf("<ul", start)
    val end: Int = errors.indexOf("</ul>", ul)
    errors.substring(ul, end).split("<li>").toSeq.drop(1)

  private val archiveTerms: String =
    """<?xml version="1.0" encoding="UTF-8"?>
      |<Terms>
      |  <term id="archive" selector="yes">
      |    <name lang="en" n="archive" plural="archives"/>
      |    <name lang="ru" n="архив" plural="архивы"/>
      |  </term>
      |  <term id="book" selector="yes">
      |    <name lang="en" n="book" plural="books"/>
      |    <name lang="ru" n="книга" plural="книги"/>
      |  </term>
      |</Terms>
      |""".stripMargin

  private val files: Map[String, String] = Map(
    "_site_config.yml" -> siteConfig,
    "_terms.xml" -> archiveTerms,
    "names.md" ->
      """---
        |title: Имена
        |---
        |Names.
        |""".stripMargin,
    "about.md" ->
      """---
        |title: About
        |---
        |See [дела](/archive-collections).
        |""".stripMargin,
    "archive.xml" ->
      """<store ref="archive" plural="yes">
        |  <by selector="archive">
        |    <file>books.xml</file>
        |    <file>rgada.xml</file>
        |    <file>bare.xml</file>
        |    <file>rgia.xml</file>
        |  </by>
        |</store>
        |""".stripMargin,
    "archive/books.xml" ->
      """<store ref="book" plural="yes">
        |  <title/>
        |  <by selector="book">
        |    <file>derzhavin.xml</file>
        |  </by>
        |</store>
        |""".stripMargin,
    "archive/books/book/derzhavin.xml" ->
      """<collection n="Державин">
        |  <title>Переписка</title>
        |  <abstract><p>From the notes.</p></abstract>
        |</collection>
        |""".stripMargin,
    "archive/rgada.xml" ->
      """<collection n="3140" alias="rgada">
        |  <name lang="ru" n="РГАДА"/>
        |  <title>О секте</title>
        |  <abstract><p>Донос</p></abstract>
        |</collection>
        |""".stripMargin,
    "archive/bare.xml" ->
      """<collection n="bare">
        |  <title>Bare</title>
        |</collection>
        |""".stripMargin,
    "archive/rgia.xml" ->
      """<collection>
        |  <name n="rgia"/>
        |</collection>
        |""".stripMargin
  )

  test("wraps StoreIndex as org.podval.store") {
    withSite(): (site, _) =>
      val root: Page = site.pages.pages.find(StoreIndexes.isRootStore).get
      val tree = StoreTree.node(root)
      assert(StoreTree.node(root) eq tree)
      val atRoot = StoreTree.resolvePage(tree, "/").get
      assert(atRoot.page.path == root.path)
      assert(atRoot.hop.isEmpty)
      assert(StoreTree.by(atRoot.page).map(_.selector) == Some(site.terms.selector("archive")))
      assert(root.names.doFind(Language.English.toSpec).name == "archives")
      assert(root.names.doFind(Language.Russian.toSpec).name == "архивы")
      assert(site.pages.siteStore.resolve("/archives").structureNames == Seq("archives"))
      assert(site.pages.rewriteRequest(Path.fromHref("/archives")).contains(root.path))
      assert(site.pages.rewriteRequest(Path.fromHref("/Archives")).isEmpty)
      assert(site.pages.rewriteRequest(Path.fromHref("/Архивы")).isEmpty)
      assert(StoreTree.pageOf(tree.resolve("/archive").last).isEmpty)
      assert(StoreTree.pageAt(tree, "/archive").isEmpty)
      val books = tree.resolve("/books")
      assert(books.last.names.hasName("книги"))
      assert(books.last.names.hasName("books"))
      // First segment is the archive By hop. The root's stored name is the lexicon plural.
      assert(books.structureNames == Seq("archive", "books"))
      val booksResolved = StoreTree.resolvePage(tree, "/books").get
      assert(booksResolved.path.structureNames == books.structureNames)
      assert(booksResolved.hop.map(_.selector) == Some(site.terms.selector("archive")))
      assert(StoreTree.by(booksResolved.page).map(_.selector) == Some(site.terms.selector("book")))
      assert(booksResolved.hop.map(_.selector) != StoreTree.by(booksResolved.page).map(_.selector))
      val derzhavin = tree.resolve("/books/Державин")
      assert(derzhavin.last.names.hasName("Державин"))
      assert(derzhavin.structureNames == Seq("archive", "books", "book", "Державин"))
      val derzhavinResolved = StoreTree.resolvePage(tree, "/books/Державин").get
      assert(derzhavinResolved.path.structureNames == derzhavin.structureNames)
      assert(derzhavinResolved.hop.map(_.selector) == Some(site.terms.selector("book")))
      assert(StoreTree.by(derzhavinResolved.page).map(_.selector) == Some(site.terms.selector("document")))
      assert(derzhavinResolved.hop.map(_.selector) != StoreTree.by(derzhavinResolved.page).map(_.selector))
      val rgada = root.store.flatMap(_.boundChildren.find(_.store.exists(content =>
        content.alias match
          case StoreIndex.ParsedAlias.Good(file) => file.name == "rgada"
          case StoreIndex.ParsedAlias.Absent | StoreIndex.ParsedAlias.Bad(_) => false
      )))
      assert(rgada.isDefined)
      assert(tree.resolve("/rgada").last.names.hasName("РГАДА"))
      val booksPage = StoreTree.pageOf(tree.resolve("/books").last).get
      assert(site.pages.rewriteRequest(Path.fromHref("/books")).contains(booksPage.path))
      val from: Page = site.pages.pages.head
      val hop: Path = Path("archive", "books", "book", "index").html
      assert(!site.pages.pages.exists(_.path == hop))
      site.pages.resolve(hop.toString, None, from).foreach: link =>
        assert(site.pages.pages.exists(_ eq link.page))
      assert(site.pages.resolve("/books", None, from).map(_.page.real).contains(booksPage))
      val derzhavinPage = StoreTree.pageOf(derzhavin.last).get
      assert(site.pages.rewriteRequest(Path.fromHref("/books/Державин")).contains(derzhavinPage.path))
      assert(site.pages.resolve("/books/Державин", None, from).map(_.page.real).contains(derzhavinPage))
      val table: Seq[CollectionAliases.Entry] = CollectionAliases.entries(site.pages)
      assert(table.exists(_.from == Seq("rgada")), table.map(_.from).toString)
      assert(!table.exists(_.from == Seq("collections")), table.map(_.from).toString)
      val siteStore = site.pages.siteStore
      assert(siteStore.names.hasName("Archive Fixture"))
      assert(siteStore.stores.exists(store => StoreTree.pageOf(store).exists(StoreIndexes.isRootStore)))
      assert(StoreTree.pageAt(siteStore, "/rgada").isEmpty)
      val rgia = site.pages.pages.find(_.names.hasName("rgia")).get
      assert(ArchivePath.pageDisplayName(rgia) == "rgia")
      assert(rgia.listTitle == "rgia")
  }

  test("a store path with .xml is the published TEI, not the HTML page") {
    withSite(Map(
      "archive/books/book/derzhavin/059.xml" ->
        """<TEI>
          |  <teiHeader><fileDesc><titleStmt><title>059</title></titleStmt></fileDesc></teiHeader>
          |  <text xml:lang="he"><body><p>שלום</p></body></text>
          |</TEI>
          |""".stripMargin
    )): (site, target) =>
      def rewritten(href: String): Option[String] =
        site.pages.rewriteRequest(Path.fromHref(href)).map(_.toString)
      val htmlPath: String = rewritten("/books/Державин/059").getOrElse("")
      assert(htmlPath.endsWith(".html"), rewritten("/books/Державин/059"))
      assert(rewritten("/books/Державин/059.html").contains(htmlPath))
      assert(rewritten("/books/Державин/059.xml").isEmpty)
      val writtenXml: File = File(target, htmlPath.stripPrefix("/").stripSuffix(".html") + ".xml")
      assert(writtenXml.isFile, writtenXml.toString)
      val tei: String = Files.read(writtenXml)
      assert(tei.contains("<TEI"), tei.take(200))
      assert(!tei.contains("<html"), tei.take(200))
  }

  test("writes archive-collections tree and archive-index flat list") {
    withSite(): (_, target) =>
      assert(File(target, "archive-collections.html").isFile)
      assert(File(target, "archive-index.html").isFile)
      val tree: String = html(target, "archive-collections.html")
      assert(tree.contains("<title>Дерево | Archive Fixture</title>"), tree)
      assert(tree.contains("""class="tree-index""""), tree)
      assert(tree.contains("<em>архив</em>"), tree)
      assert(tree.contains("Книги"), tree)
      assert(!tree.contains("Книги:"), tree)
      assert(tree.contains(">rgia<"), tree)
      assert(!tree.contains("rgia:"), tree)
      assert(!tree.contains("Rgia"), tree)
      assert(tree.contains("<em>книга</em>"), tree)
      assert(tree.contains("Державин: Переписка"), tree)
      assert(tree.contains("РГАДА: О секте"), tree)
      val booksHref: Int = tree.indexOf("""href="/archive/books/index.html"""")
      val derzhavinHref: Int = tree.indexOf("Державин: Переписка")
      val rgadaHref: Int = tree.indexOf("РГАДА: О секте")
      assert(booksHref >= 0, tree)
      assert(derzhavinHref > booksHref, tree)
      assert(rgadaHref > derzhavinHref, tree)
      val flat: String = html(target, "archive-index.html")
      assert(flat.contains("<title>Коллекции | Archive Fixture</title>"), flat)
      assert(flat.contains("архив Книги / книга Державин: Переписка"), flat)
      assert(flat.contains("архив РГАДА: О секте"), flat)
      assert(flat.contains("From the notes."), flat)
      assert(flat.contains("Донос"), flat)
      val derzhavinItem: Int = flat.indexOf("книга Державин")
      val rgadaItem: Int = flat.indexOf("архив РГАДА")
      assert(derzhavinItem >= 0 && rgadaItem > derzhavinItem, flat)
      val body: String = flat.substring(flat.indexOf("page-body"), flat.indexOf("</article>"))
      val items: Int = "<li>".r.findAllMatchIn(body).size
      val abstracts: Int = "<abstract".r.findAllMatchIn(body).size
      assert(abstracts == items, s"abstracts=$abstracts items=$items $body")
      assert(body.contains("<abstract></abstract>"), body)
  }

  test("one root store is left off the descendant path") {
    withSite(): (site, target) =>
      val page: Page = site.pages.pages.find(_.title.contains("Переписка")).get
      val doc: String = html(target, page.path.toString.dropWhile(_ == '/'))
      val nav: String = storePath(doc)
      assert(!nav.contains("Архивы"), nav)
      assert(nav.contains("Книги"), nav)
      assert(site.pages.rewriteRequest(Path.fromHref("/collections")).isEmpty)
      assert(site.pages.rewriteRequest(Path.fromHref("/years")).isEmpty)
  }

  test("a second root store stays on the descendant path") {
    withSite(Map(
      "other.xml" ->
        """<store>
          |  <by selector="archive"/>
          |</store>
          |""".stripMargin
    )): (site, target) =>
      val page: Page = site.pages.pages.find(_.title.contains("Переписка")).get
      val doc: String = html(target, page.path.toString.dropWhile(_ == '/'))
      val nav: String = storePath(doc)
      assert(nav.contains("Архивы"), nav)
  }

  private def storePath(doc: String): String =
    val start: Int = doc.indexOf("""class="store-path"""")
    assert(start >= 0, doc)
    doc.substring(start, doc.indexOf("</nav>", start))

  test("home refreshes to archive-index; header lists Дерево after Имена") {
    withSite(): (_, target) =>
      val index: String = html(target, "index.html")
      assert(index.toLowerCase.contains("refresh"), index)
      assert(index.contains("/archive-index.html"), index)
      val tree: String = html(target, "archive-collections.html")
      val nav: String = tree.substring(tree.indexOf("site-nav"))
      val namesHref: Int = nav.indexOf("""href="/names.html"""")
      val collectionsHref: Int = nav.indexOf("""href="/archive-collections.html"""")
      val aboutHref: Int = nav.indexOf("""href="/about.html"""")
      assert(namesHref >= 0 && collectionsHref > namesHref && aboutHref > collectionsHref, nav)
      assert(tree.contains("""class="page-title"""), tree)
      assert(tree.contains("Дерево"), tree)
  }

  test("store and selector names follow site lang") {
    val english: String = siteConfig.replace("lang: ru", "lang: en")
    withSite(Map("_site_config.yml" -> english)): (_, target) =>
      val tree: String = html(target, "archive-collections.html")
      assert(tree.contains("<title>Tree | Archive Fixture</title>"), tree)
      assert(tree.contains("<em>archive</em>"), tree)
      assert(tree.contains("Books"), tree)
      assert(!tree.contains("Books:"), tree)
      assert(tree.contains(">rgia<"), tree)
      assert(!tree.contains("rgia:"), tree)
      assert(!tree.contains("Rgia"), tree)
      assert(tree.contains("<em>book</em>"), tree)
      assert(!tree.contains("<em>архив</em>"), tree)
      val flat: String = html(target, "archive-index.html")
      assert(flat.contains("<title>Collections | Archive Fixture</title>"), flat)
      assert(flat.contains("archive Books / book Державин"), flat)
  }

  test("a plural store whose title equals its name uses one label in the tree and the directory") {
    withSite(Map(
      "archive/books.xml" ->
        """<store ref="book" plural="yes">
          |  <title>Книги</title>
          |  <by selector="book">
          |    <file>derzhavin.xml</file>
          |  </by>
          |</store>
          |""".stripMargin
    )): (_, target) =>
      val tree: String = html(target, "archive-collections.html")
      val directory: String = html(target, "archive/index.html")
      val books: String = html(target, "archive/books/index.html")
      assert(tree.contains(">Книги</a>"), tree)
      assert(!tree.contains("Книги:"), tree)
      assert(!tree.contains("Книги: Книги"), tree)
      assert(directory.contains("Книги"), directory)
      assert(!directory.contains("Книги:"), directory)
      val at: Int = books.indexOf("""class="store-current"""")
      assert(at >= 0, books)
      val line: String = books.substring(at, books.indexOf("</l>", at))
      assert(line.contains("Книги"), line)
      assert(!line.contains("Книги:"), line)
      assert(!line.contains(": "), line)
  }

  test("does not rewrite /collections; one root stays off the path without that alias") {
    withSite(): (site, target) =>
      assert(!File(target, "collections.html").isFile)
      assert(site.pages.rewriteRequest(Path.fromHref("/collections")).isEmpty)
      val table: Seq[CollectionAliases.Entry] = CollectionAliases.entries(site.pages)
      assert(!table.exists(_.from == Seq("collections")), table.map(_.from).toString)
      assert(CollectionAliases.rewrite(Path.fromHref("/collections"), table).isEmpty)
      val about: String = html(target, "about.html")
      assert(about.contains("""href="/archive-collections.html""""), about)
  }

  test("renders a file at the collections and index paths above the lists") {
    withSite(Map(
      "archive-collections.md" ->
        """---
          |title: Дела по архивам
          |---
          |Дерево.
          |""".stripMargin,
      "archive-index.md" ->
        """---
          |title: Дела
          |---
          |Список.
          |""".stripMargin
    )): (site, target) =>
      val tree: String = html(target, "archive-collections.html")
      assert(tree.contains("""<h1 class="page-title">Дела по архивам</h1>"""), tree)
      assert(tree.contains("Дерево."), tree)
      val proseAt: Int = tree.indexOf("Дерево.")
      val listAt: Int = tree.indexOf("tree-index")
      assert(proseAt >= 0 && listAt > proseAt, tree)
      val flat: String = html(target, "archive-index.html")
      assert(flat.contains("""<h1 class="page-title">Дела</h1>"""), flat)
      assert(flat.contains("Список."), flat)
      val flatProse: Int = flat.indexOf("Список.")
      val flatList: Int = flat.indexOf("Державин")
      assert(flatProse >= 0 && flatList > flatProse, flat)
      assert(site.pages.pages.count(_.path.toString == "/archive-collections.html") == 1)
      assert(site.pages.pages.count(_.path.toString == "/archive-index.html") == 1)
      val errors: String = html(target, "errors.html")
      assert(!errors.contains("Duplicates for the path"), errors)
  }

  test("a site file that repeats document fails") {
    val caught: IllegalArgumentException = intercept[IllegalArgumentException] {
      openSite(Map(
        "_site_config.yml" -> refConfig,
        "_terms.xml" ->
          """<Terms>
            |  <term id="document" selector="yes">
            |    <name lang="en" n="document"/>
            |  </term>
            |</Terms>
            |""".stripMargin
      ))(_ => ())
    }
    assert(caught.getMessage.contains("Duplicate term ids: document"), caught.getMessage)
  }

  test("ref and plural are a pair and the message names the source") {
    def fails(file: String, xml: String, phrase: String)(labelOf: Page => IndexLabel): Unit =
      openSite(Map(
        "_site_config.yml" -> refConfig,
        file -> xml
      )): site =>
        site.generate()
        val items: Seq[String] = badLabelItems(html(site.targetDirectory, "errors.html"))
        val hits: Seq[String] = items.filter(item => item.contains(phrase) && item.contains(s"/$file"))
        assert(hits.length == 1, items.mkString("\n"))
        assert(hits.head.contains(s"bad label: $phrase"), hits.head)
        val page: Page = site.pages.pages.find(_.sourcePath.exists(_.toString == s"/$file")).get
        assert(labelOf(page) == IndexLabel.Rejected)

    fails("plural.xml", """<store plural="yes"/>""", "plural without ref")(_.store.get.label)
    fails("lists.xml", """<entityLists plural="yes"/>""", "plural without ref")(page =>
      page.doc.flatMap(_.asEntityLists).get.index.label
    )
    fails("ref-only.xml", """<store ref="book"/>""", "ref without plural")(_.store.get.label)
    fails(
      "named.xml",
      """<store ref="book" plural="yes"><name lang="en" n="books"/></store>""",
      "ref with names"
    )(_.store.get.label)
    fails("missing.xml", """<store ref="nope" plural="yes"/>""", "Unknown term: nope")(_.store.get.label)
    fails("rooted.xml", """<store ref="book" plural="yes" n="books"/>""", "ref with names")(_.store.get.label)
  }

  test("a store with no ref is NoLabel and records no bad label") {
    openSite(Map(
      "_site_config.yml" -> refConfig,
      "plain.xml" -> "<store/>"
    )): site =>
      site.generate()
      val page: Page = site.pages.pages.find(_.sourcePath.exists(_.toString == "/plain.xml")).get
      assert(page.store.get.label == IndexLabel.NoLabel)
      assert(!html(site.targetDirectory, "errors.html").contains("""id="bad-label""""))
  }

  test("a year, tree, and flat re-home does not add a second bad label") {
    withSite(Map(
      "archive/rgada/900.xml" ->
        """<TEI>
          |  <teiHeader>
          |    <fileDesc><titleStmt><title>t</title></titleStmt></fileDesc>
          |    <profileDesc>
          |      <creation><date when="1798-08-11">11 августа 1798</date></creation>
          |    </profileDesc>
          |  </teiHeader>
          |  <text xml:lang="ru"><body><p>hello</p></body></text>
          |</TEI>
          |""".stripMargin,
      "archive-collections.xml" -> """<store plural="yes"/>""",
      "archive-index.xml" -> """<store ref="book"/>""",
      "archive-years.xml" -> """<store ref="nope" plural="yes"/>"""
    )): (_, target) =>
      assert(html(target, "archive-collections.html").contains("""class="tree-index""""))
      assert(html(target, "archive-index.html").contains("Державин"))
      assert(html(target, "archive-years.html").contains("""class="year-index""""))
      val items: Seq[String] = badLabelItems(html(target, "errors.html"))
      assert(items.count(_.contains("/archive-collections.xml")) == 1, items.mkString("\n"))
      assert(items.count(_.contains("plural without ref")) == 1, items.mkString("\n"))
      assert(items.count(_.contains("/archive-index.xml")) == 1, items.mkString("\n"))
      assert(items.count(_.contains("ref without plural")) == 1, items.mkString("\n"))
      assert(items.count(_.contains("/archive-years.xml")) == 1, items.mkString("\n"))
      assert(items.count(_.contains("Unknown term: nope")) == 1, items.mkString("\n"))
  }

  test("a year, tree, and flat re-home does not add a second bad selector") {
    withSite(Map(
      "archive/rgada/900.xml" ->
        """<TEI>
          |  <teiHeader>
          |    <fileDesc><titleStmt><title>t</title></titleStmt></fileDesc>
          |    <profileDesc>
          |      <creation><date when="1798-08-11">11 августа 1798</date></creation>
          |    </profileDesc>
          |  </teiHeader>
          |  <text xml:lang="ru"><body><p>hello</p></body></text>
          |</TEI>
          |""".stripMargin,
      "archive-collections.xml" -> """<store plural="yes"/>""",
      "archive-index.xml" -> """<store ref="book"/>""",
      "archive-years.xml" -> """<store ref="nope" plural="yes"><by selector=".."/></store>"""
    )): (_, target) =>
      assert(html(target, "archive-collections.html").contains("""class="tree-index""""))
      assert(html(target, "archive-index.html").contains("Державин"))
      assert(html(target, "archive-years.html").contains("""class="year-index""""))
      val errors: String = html(target, "errors.html")
      val sentence: String = "selector '..' is not a file name"
      assert(errors.split(java.util.regex.Pattern.quote(sentence), -1).length - 1 == 1, errors)
  }

  test("a year re-home records one bad alias and one bad selector") {
    withSite(Map(
      "archive/rgada/900.xml" ->
        """<TEI>
          |  <teiHeader>
          |    <fileDesc><titleStmt><title>t</title></titleStmt></fileDesc>
          |    <profileDesc>
          |      <creation><date when="1798-08-11">11 августа 1798</date></creation>
          |    </profileDesc>
          |  </teiHeader>
          |  <text xml:lang="ru"><body><p>hello</p></body></text>
          |</TEI>
          |""".stripMargin,
      "archive-years.xml" -> """<store alias="col.v2"><by selector="a/b"/></store>"""
    )): (_, target) =>
      val years: String = html(target, "archive-years.html")
      assert(years.contains("""class="year-index""""), years)
      val errors: String = html(target, "errors.html")
      val aliasSentence: String = "alias 'col.v2' is not a file name"
      val selectorSentence: String = "selector 'a/b' is not a file name"
      assert(errors.split(java.util.regex.Pattern.quote(aliasSentence), -1).length - 1 == 1, errors)
      assert(errors.split(java.util.regex.Pattern.quote(selectorSentence), -1).length - 1 == 1, errors)
  }

  test("an unknown axis on a collection is not By(document)") {
    openSite(Map(
      "_site_config.yml" -> refConfig,
      "fund.xml" ->
        """<collection>
          |  <by selector="missing-axis">
          |    <file>one.xml</file>
          |  </by>
          |</collection>
          |""".stripMargin,
      "fund/missing-axis/one.xml" ->
        """<TEI>
          |  <teiHeader>
          |    <fileDesc><titleStmt><title>t</title></titleStmt></fileDesc>
          |    <profileDesc>
          |      <creation><date when="1798-08-11">11 августа 1798</date></creation>
          |    </profileDesc>
          |  </teiHeader>
          |  <text xml:lang="ru"><body><p>hello</p></body></text>
          |</TEI>
          |""".stripMargin,
      "plain.xml" -> "<collection/>"
    )): site =>
      site.generate()
      val errors: String = html(site.targetDirectory, "errors.html")
      val sentence: String = "unknown axis: 'missing-axis' is not a selector"
      assert(errors.split(java.util.regex.Pattern.quote(sentence), -1).length - 1 == 1, errors)
      assert(errors.contains(s"$sentence (/fund.xml)"), errors)
      val fund: Page = site.pages.pages.find(_.sourcePath.exists(_.toString == "/fund.xml")).get
      fund.store.get.axis match
        case StoreAxis.Unknown(file) => assert(file.name == "missing-axis")
        case other => fail(other.toString)
      assert(StoreTree.by(fund).isEmpty)
      assert(fund.store.get.boundChildren.exists(_.sourcePath.exists(_.toString == "/fund/missing-axis/one.xml")))
      val one: Page =
        site.pages.pages.find(_.sourcePath.exists(_.toString == "/fund/missing-axis/one.xml")).get
      assert(one.publishedPath.path.contains("missing-axis"), one.publishedPath.toString)
      val documentWord: String = site.terms.word("document")(using site.languageSpec)
      val oneHtml: String = html(site.targetDirectory, one.publishedPath.toString.stripPrefix("/"))
      val at: Int = oneHtml.indexOf("""class="store-current"""")
      assert(at >= 0, oneHtml)
      val heading: String = oneHtml.substring(at, oneHtml.indexOf("</l>", at))
      assert(!heading.contains(documentWord), heading)
      val address: String = ArchivePath.addressLabel(one)
      assert(address.nonEmpty, address)
      assert(!address.contains(documentWord), address)
      val plain: Page = site.pages.pages.find(_.sourcePath.exists(_.toString == "/plain.xml")).get
      assert(plain.store.get.isInstanceOf[CollectionContent])
      assert(plain.store.get.axis == StoreAxis.Absent)
      assert(StoreTree.by(plain).map(_.selector) == Some(site.terms.selector("document")))
  }

  test("a bad selector on a collection is not By(document)") {
    openSite(Map(
      "_site_config.yml" -> refConfig,
      "fund.xml" ->
        """<collection>
          |  <by selector="a/b"/>
          |</collection>
          |""".stripMargin,
      "fund/one.xml" ->
        """<TEI>
          |  <teiHeader>
          |    <fileDesc><titleStmt><title>t</title></titleStmt></fileDesc>
          |    <profileDesc>
          |      <creation><date when="1798-08-11">11 августа 1798</date></creation>
          |    </profileDesc>
          |  </teiHeader>
          |  <text xml:lang="ru"><body><p>hello</p></body></text>
          |</TEI>
          |""".stripMargin
    )): site =>
      site.generate()
      val errors: String = html(site.targetDirectory, "errors.html")
      val sentence: String = "selector 'a/b' is not a file name"
      assert(errors.split(java.util.regex.Pattern.quote(sentence), -1).length - 1 == 1, errors)
      assert(errors.contains(s"$sentence (/fund.xml)"), errors)
      val fund: Page = site.pages.pages.find(_.sourcePath.exists(_.toString == "/fund.xml")).get
      assert(fund.store.get.axis == StoreAxis.Bad("a/b"), fund.store.get.axis)
      assert(StoreTree.by(fund).isEmpty)
      assert(fund.store.get.boundChildren.exists(_.sourcePath.exists(_.toString == "/fund/one.xml")))
      val one: Page =
        site.pages.pages.find(_.sourcePath.exists(_.toString == "/fund/one.xml")).get
      val documentWord: String = site.terms.word("document")(using site.languageSpec)
      val oneHtml: String = html(site.targetDirectory, one.publishedPath.toString.stripPrefix("/"))
      val at: Int = oneHtml.indexOf("""class="store-current"""")
      assert(at >= 0, oneHtml)
      val heading: String = oneHtml.substring(at, oneHtml.indexOf("</l>", at))
      assert(!heading.contains(documentWord), heading)
      val address: String = ArchivePath.addressLabel(one)
      assert(address.nonEmpty, address)
      assert(!address.contains(documentWord), address)
  }

  test("an alias is one file-name segment") {
    openSite(Map(
      "_site_config.yml" -> refConfig,
      "keep.xml" -> """<collection alias="file.1"/>""",
      "pad.xml" -> """<collection alias="  col  "/>""",
      "strip.xml" -> """<collection alias="col.v2"><title>Strip</title></collection>""",
      "slash.xml" -> """<collection alias="a/b"/>""",
      "dot.xml" -> """<collection alias="."/>""",
      "dots.xml" -> """<collection alias=".."/>""",
      "blank.xml" -> """<collection alias=""/>""",
      "nest.xml" -> "<store><file>child.xml</file></store>",
      "nest/child.xml" -> """<collection alias="   "/>"""
    )): site =>
      site.generate()
      def page(source: String): Page =
        site.pages.pages.find(_.sourcePath.exists(_.toString == source)).get
      val errors: String = html(site.targetDirectory, "errors.html")
      def times(sentence: String): Int =
        errors.split(java.util.regex.Pattern.quote(sentence), -1).length - 1
      val table: Seq[CollectionAliases.Entry] = CollectionAliases.entries(site.pages)
      def rows(source: String): Seq[String] = errors.split("<li>").filter(_.contains(source)).toSeq

      val keep: Page = page("/keep.xml")
      keep.store.get.alias match
        case StoreIndex.ParsedAlias.Good(file) => assert(file.name == "file.1")
        case StoreIndex.ParsedAlias.Absent | StoreIndex.ParsedAlias.Bad(_) =>
          fail(keep.store.get.alias.toString)
      assert(table.exists(_.from == Seq("file.1")), table.map(_.from).toString)
      assert(!table.exists(_.from == Seq("file")), table.map(_.from).toString)
      assert(site.pages.rewriteRequest(Path.fromHref("/file.1")).contains(keep.path))
      assert(site.pages.rewriteRequest(Path.fromHref("/file")).isEmpty)

      val pad: Page = page("/pad.xml")
      pad.store.get.alias match
        case StoreIndex.ParsedAlias.Good(file) => assert(file.name == "col")
        case StoreIndex.ParsedAlias.Absent | StoreIndex.ParsedAlias.Bad(_) =>
          fail(pad.store.get.alias.toString)
      val col: Seq[CollectionAliases.Entry] = table.filter(_.from == Seq("col"))
      assert(col.map(_.index) == Seq(pad.path), table.map(entry => entry.from -> entry.index).toString)
      assert(rows("/pad.xml").forall(row => !row.contains("file name:") && !row.contains("collides")), errors)

      val strip: Page = page("/strip.xml")
      assert(strip.path.file(site.targetDirectory).isFile, strip.path.toString)
      strip.store.get.alias match
        case StoreIndex.ParsedAlias.Bad(text) => assert(text == "col.v2")
        case StoreIndex.ParsedAlias.Absent | StoreIndex.ParsedAlias.Good(_) =>
          fail(strip.store.get.alias.toString)
      assert(!table.exists(_.from == Seq("col.v2")), table.map(_.from).toString)
      assert(site.pages.rewriteRequest(Path.fromHref("/col")).contains(pad.path))
      assert(site.pages.rewriteRequest(Path.fromHref("/col.v2")).isEmpty)
      assert(rows("/strip.xml").forall(!_.contains("collides")), errors)
      assert(times("alias 'col.v2' is not a file name") == 1, errors)
      assert(rows("/strip.xml").forall(!_.contains("malformed XML")), errors)

      Seq("/slash.xml" -> "a/b", "/dot.xml" -> ".", "/dots.xml" -> "..").foreach: (source, text) =>
        val bad: Page = page(source)
        bad.store.get.alias match
          case StoreIndex.ParsedAlias.Bad(found) => assert(found == text)
          case StoreIndex.ParsedAlias.Absent | StoreIndex.ParsedAlias.Good(_) =>
            fail(bad.store.get.alias.toString)
        assert(times(s"alias '$text' is not a file name") == 1, errors)
      Seq(".", "..", "a", "b").foreach: segment =>
        assert(!table.exists(_.from == Seq(segment)), table.map(_.from).toString)
        assert(site.pages.rewriteRequest(Path.fromHref("/" + segment)).isEmpty)

      page("/blank.xml").store.get.alias match
        case StoreIndex.ParsedAlias.Absent => ()
        case other => fail(other.toString)
      assert(rows("/blank.xml").forall(!_.contains("alias '")), errors)

      val nest: Page = page("/nest.xml")
      assert(nest.store.get.boundChildren.exists(_.sourcePath.exists(_.toString == "/nest/child.xml")))
      page("/nest/child.xml").store.get.alias match
        case StoreIndex.ParsedAlias.Absent => ()
        case other => fail(other.toString)
      assert(!errors.contains("collection alias is empty"), errors)
  }

  test("a later bad selector does not replace a resolved book axis") {
    openSite(Map(
      "_site_config.yml" -> refConfig,
      "_terms.xml" ->
        """<Terms>
          |  <term id="book" selector="yes">
          |    <name lang="en" n="book" plural="books"/>
          |  </term>
          |</Terms>
          |""".stripMargin,
      "shelf.xml" ->
        """<collection>
          |  <by selector="book"/>
          |  <by selector="a/b">
          |    <file>one.xml</file>
          |  </by>
          |</collection>
          |""".stripMargin
    )): site =>
      site.generate()
      val errors: String = html(site.targetDirectory, "errors.html")
      val sentence: String = "selector 'a/b' is not a file name"
      assert(errors.split(java.util.regex.Pattern.quote(sentence), -1).length - 1 == 1, errors)
      val shelf: Page = site.pages.pages.find(_.sourcePath.exists(_.toString == "/shelf.xml")).get
      val store: StoreContent = shelf.store.get
      store.axis match
        case StoreAxis.Resolved(file, selector) =>
          assert(file.name == "book", file.name)
          assert(selector.id == "book", selector.id)
        case other => fail(other.toString)
      assert(StoreTree.by(shelf).exists(_.selector.id == "book"))
      assert(StoreListing.members(store.listings).isEmpty, store.listings)
      val bad: Seq[StoreListing.BadSelector] =
        store.listings.collect { case row: StoreListing.BadSelector => row }
      assert(bad.map(row => (row.file.name, row.selector)) == Seq(("one.xml", "a/b")), bad)
  }

  test("a year re-home does not add a second unknown axis") {
    withSite(Map(
      "archive/rgada/900.xml" ->
        """<TEI>
          |  <teiHeader>
          |    <fileDesc><titleStmt><title>t</title></titleStmt></fileDesc>
          |    <profileDesc>
          |      <creation><date when="1798-08-11">11 августа 1798</date></creation>
          |    </profileDesc>
          |  </teiHeader>
          |  <text xml:lang="ru"><body><p>hello</p></body></text>
          |</TEI>
          |""".stripMargin,
      "archive-collections.xml" -> """<store plural="yes"/>""",
      "archive-index.xml" -> """<store ref="book"/>""",
      "archive-years.xml" -> """<store><by selector="missing-axis"/></store>"""
    )): (_, target) =>
      assert(html(target, "archive-collections.html").contains("""class="tree-index""""))
      assert(html(target, "archive-index.html").contains("Державин"))
      assert(html(target, "archive-years.html").contains("""class="year-index""""))
      val errors: String = html(target, "errors.html")
      val sentence: String = "unknown axis: 'missing-axis' is not a selector"
      assert(errors.split(java.util.regex.Pattern.quote(sentence), -1).length - 1 == 1, errors)
  }

  test("a ref with no plural in the site language is a bad label") {
    val sentence: String = "No plural for term shelf (ru)"
    val terms: String =
      """<Terms>
        |  <term id="shelf" selector="yes">
        |    <name lang="en" n="shelf" plural="shelves"/>
        |    <name lang="ru" n="полка"/>
        |  </term>
        |</Terms>
        |""".stripMargin
    def check(file: String, xml: String)(labelOf: Page => IndexLabel)(extra: (Site, Page) => Unit): Unit =
      openSite(Map(
        "_site_config.yml" -> refConfig,
        "_terms.xml" -> terms,
        file -> xml
      )): site =>
        site.generate()
        val items: Seq[String] = badLabelItems(html(site.targetDirectory, "errors.html"))
        val hits: Seq[String] = items.filter(item => item.contains(sentence) && item.contains(s"/$file"))
        assert(hits.length == 1, items.mkString("\n"))
        assert(hits.head.contains(s"bad label: $sentence"), hits.head)
        val page: Page = site.pages.pages.find(_.sourcePath.exists(_.toString == s"/$file")).get
        assert(labelOf(page) == IndexLabel.Rejected)
        extra(site, page)

    check("shelf.xml", """<store ref="shelf" plural="yes"/>""")(_.store.get.label) { (_, page) =>
      assert(!page.names.names.exists(_.name.contains("shelves")))
    }
    check("lists.xml", """<entityLists ref="shelf" plural="yes"/>""")(page =>
      page.doc.flatMap(_.asEntityLists).get.index.label
    ) { (site, page) =>
      val published: String = html(site.targetDirectory, page.publishedPath.toString.stripPrefix("/"))
      assert(!published.contains("shelves"), published)
    }
  }

  test("prose on the tree and flat indexes is a backlink and a generated href is not") {
    withSite(Map(
      "archive-collections.md" -> "Смотри [имена](/names.html).\n",
      "archive-index.md" -> "Смотри [о сайте](/about.html).\n"
    )): (site, target) =>
      val names: String = html(target, "names.html")
      val namesBack: Int = names.indexOf("class=\"backlinks\"")
      assert(namesBack >= 0, names)
      assert(names.substring(namesBack).contains("/archive-collections.html"), names)
      val about: String = html(target, "about.html")
      val aboutBack: Int = about.indexOf("class=\"backlinks\"")
      assert(aboutBack >= 0, about)
      assert(about.substring(aboutBack).contains("/archive-index.html"), about)
      assert(!html(target, "archive-collections.html").contains("class=\"backlinks\""))
      assert(!html(target, "archive-index.html").contains("class=\"backlinks\""))
      val fromIndexes: Seq[org.podval.tools.publish.site.BackLink] = site.backLinks.all.filter: link =>
        val from: String = link.from.publishedPath.toString
        from == "/archive-collections.html" || from == "/archive-index.html"
      assert(fromIndexes.exists(_.to.page.publishedPath.toString == "/names.html"))
      assert(fromIndexes.exists(_.to.page.publishedPath.toString == "/about.html"))
      assert(!fromIndexes.exists(_.to.page.title.contains("Переписка")))
  }
