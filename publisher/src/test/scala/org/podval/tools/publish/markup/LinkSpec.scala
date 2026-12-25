package org.podval.tools.publish.markup

import org.podval.tools.publish.TempSite
import org.podval.tools.publish.page.{ResolvedLink, Page}
import org.podval.tools.publish.path.Path
import org.podval.tools.publish.site.Site
import org.scalatest.funsuite.AnyFunSuite

final class LinkSpec extends AnyFunSuite:
  private def resolve(ref: String, kind: Option[EntityKind], from: Page): Option[ResolvedLink] =
    from.site.pages.resolve(ref, kind, from)

  private def withSite(body: Site => Unit): Unit =
    TempSite.withSite(Map(
      "_site_config.yml" ->
        """title: Link Fixture
          |description: Link.resolve tests
          |domain: link.test
          |author: Test
          |email: test@link.test
          |""".stripMargin,
      "index.md" ->
        """---
          |title: Home
          |---
          |See [[notes]] and [[notes#Alpha#One]] and [[notes#^blk]].
          |[Chunked HTML](/book/book/index.html) [One-Page HTML](/book/book.html)
          |""".stripMargin,
      "notes.md" ->
        """---
          |title: Notes Title
          |aliases:
          |  - notes-alias
          |---
          |Intro ^blk
          |
          |## Alpha
          |
          |### One
          |
          |Leaf.
          |""".stripMargin,
      "book/book.md" ->
        """---
          |title: Nested Book
          |chunk: true
          |chunk-depth: 2
          |---
          |Preamble.
          |
          |## Alpha
          |
          |Leaf.
          |""".stripMargin,
      "aliased/index.md" ->
        """---
          |permalink: /short
          |---
          |See [the child](/short/child) and [[short/child]].
          |""".stripMargin,
      "aliased/child.md" -> "Child page under the aliased directory.\n",
      "aliased/255.2.md" -> "Dotted document id under the aliased directory.\n",
      "Scala 3.5 notes.md" -> "Notes whose name has a dot followed by text.\n",
      "versioned.md" ->
        """---
          |permalink: /notes/v1.2b
          |---
          |Versioned permalink.
          |""".stripMargin,
      "archive/rgada/category/VII/inventory/2/case/3140.xml" ->
        """<collection n="3140" alias="rgada">
          |  <title>Case 3140</title>
          |</collection>
          |""".stripMargin,
      "archive/rgada/category/VII/inventory/2/case/3140/003.xml" ->
        """<TEI>
          |  <teiHeader><fileDesc><titleStmt><title>Document 003</title></titleStmt></fileDesc></teiHeader>
          |  <text><body><p>Body of 003.</p></body></text>
          |</TEI>
          |""".stripMargin
    )): (site, _) =>
      body(site)

  private def pageNamed(site: Site, name: String): Page =
    site.pages.pages.find(page => page.title == name || page.titleFromPath == name).get

  test("resolves a page by file name and by title") {
    withSite: site =>
      val home: Page = pageNamed(site, "Home")
      val byName: ResolvedLink = resolve("notes", None, home).get
      assert(!byName.isIntrapage)
      assert(byName.url == "/notes.html")
      assert(byName.fragment.isEmpty)
      val byTitle: ResolvedLink = resolve("Notes Title", None, home).get
      assert(byTitle.url == "/notes.html")
  }

  test("absolute /notes matches the source path") {
    withSite: site =>
      val home: Page = pageNamed(site, "Home")
      val link: ResolvedLink = resolve("/notes", None, home).get
      assert(link.url == "/notes.html")
  }

  test("missing page is unresolved") {
    withSite: site =>
      val home: Page = pageNamed(site, "Home")
      assert(resolve("missing-page", None, home).isEmpty)
  }

  test("first # splits path from fragment; nested section is Alpha#One") {
    withSite: site =>
      val home: Page = pageNamed(site, "Home")
      val link: ResolvedLink = resolve("notes#Alpha#One", None, home).get
      assert(link.url == "/notes.html#One")
      assert(link.fragment.map(_.id).contains("One"))
  }

  test("intrapage #Alpha and block #^blk") {
    withSite: site =>
      val notes: Page = pageNamed(site, "notes")
      val section: ResolvedLink = resolve("#Alpha", None, notes).get
      assert(section.isIntrapage)
      assert(section.fragment.get.isInstanceOf[Link.ToSection])
      assert(section.fragment.get.title == "#Alpha")
      assert(section.title == "##Alpha")
      assert(section.url == "#Alpha")
      val block: ResolvedLink = resolve("#^blk", None, notes).get
      assert(block.isIntrapage)
      assert(block.fragment.map(_.id).contains("blk"))
      assert(block.url == "#blk")
  }

  test("interpage block notes#^blk") {
    withSite: site =>
      val home: Page = pageNamed(site, "Home")
      val link: ResolvedLink = resolve("notes#^blk", None, home).get
      assert(!link.isIntrapage)
      assert(link.url == "/notes.html#blk")
  }

  test("chunked TOC /book/book/index.html is not rewritten to /book/book.html") {
    withSite: site =>
      val home: Page = pageNamed(site, "Home")
      val toc: ResolvedLink = resolve("/book/book/index.html", None, home).get
      assert(toc.url == "/book/book/")
      val full: ResolvedLink = resolve("/book/book.html", None, home).get
      assert(full.url == "/book/book.html")
      val wiki: ResolvedLink = resolve("Nested Book", None, home).get
      assert(wiki.url == "/book/book.html")
  }

  test("relative index.html from a section chunk is the TOC") {
    withSite: site =>
      val alpha: Page = site.pages.pages.find(_.path == Path("book", "book", "Alpha").html).get
      val link: ResolvedLink = resolve("index.html", None, alpha).get
      assert(link.url == "/book/book/")
  }

  test("permalink prefix /short/child and wiki short/child resolve under the aliased directory") {
    withSite: site =>
      val home: Page = pageNamed(site, "Home")
      val absolute: ResolvedLink = resolve("/short/child", None, home).get
      assert(absolute.url == "/aliased/child.html")
      val wiki: ResolvedLink = resolve("short/child", None, home).get
      assert(wiki.url == "/aliased/child.html")
      val collection: ResolvedLink = resolve("/short", None, home).get
      assert(collection.url == "/aliased/")
      assert(resolve("/short/missing", None, home).isEmpty)
      val dotted: ResolvedLink = resolve("/short/255.2", None, home).get
      assert(dotted.url == "/aliased/255.2.html")
      val dottedWiki: ResolvedLink = resolve("short/255.2", None, home).get
      assert(dottedWiki.url == "/aliased/255.2.html")
  }

  test("wiki links and permalinks keep a last-dot suffix that is not a published file type") {
    withSite: site =>
      val home: Page = pageNamed(site, "Home")
      val wiki: ResolvedLink = resolve("Scala 3.5 notes", None, home).get
      assert(wiki.url == "/Scala%203.5%20notes.html")
      val permalink: ResolvedLink = resolve("/notes/v1.2b", None, home).get
      assert(permalink.url == "/versioned.html")
      assert(site.pages.pages.exists(_.path == Path("notes", "v1.2b").html))
  }

  test("collection XML alias prefix resolves and shortens hrefs") {
    withSite: site =>
      val home: Page = pageNamed(site, "Home")
      val doc: ResolvedLink = resolve("/rgada/003", None, home).get
      assert(doc.url == "/archive/rgada/category/VII/inventory/2/case/3140/003.html")
      val collection: ResolvedLink = resolve("/rgada", None, home).get
      assert(collection.url == "/archive/rgada/category/VII/inventory/2/case/3140/")
      val long: ResolvedLink = resolve(
        "/archive/rgada/category/VII/inventory/2/case/3140/003",
        None,
        home
      ).get
      assert(long.url == "/archive/rgada/category/VII/inventory/2/case/3140/003.html")
      assert(!site.pages.pages.exists(_.path == Path("rgada").html))
  }

  test("leaf alias does not prefix-resolve a remainder") {
    withSite: site =>
      val home: Page = pageNamed(site, "Home")
      val alias: ResolvedLink = resolve("/notes-alias", None, home).get
      assert(alias.url == "/notes.html")
      assert(resolve("/notes-alias/nope", None, home).isEmpty)
  }

  test("mailto is not a self-link") {
    TempSite.withSite(Map(
      "_site_config.yml" ->
        """title: Mailto Fixture
          |description: mailto must not be a self-link
          |domain: www.alter-rebbe.org
          |author: Test
          |email: test@example.test
          |""".stripMargin,
      "index.md" ->
        """Write [olga](mailto:olga-minkina@yandex.ru) or olga-minkina@yandex.ru.
          |See [site](https://www.alter-rebbe.org/archive) and [apex](https://alter-rebbe.org/archive).
          |""".stripMargin
    )): (_, target) =>
      val errors: String = TempSite.htmlRaw(target, "errors.html")
      assert(errors.contains("spurious external"), errors)
      assert(errors.contains("https://www.alter-rebbe.org/archive"), errors)
      assert(!errors.contains("https://alter-rebbe.org/archive"), errors)
      assert(!errors.contains("olga-minkina"), errors)
  }

  test("a protocol-relative url on another host is off-site") {
    TempSite.withSite(Map(
      "_site_config.yml" ->
        """title: Protocol Relative
          |description: //host is off-site
          |domain: link.test
          |author: Test
          |email: test@link.test
          |""".stripMargin,
      "index.md" ->
        """---
          |title: Home
          |---
          |[cdn](//cdn.example/a.png)
          |![cdn](//cdn.example/a.png)
          |""".stripMargin
    )): (_, target) =>
      val page: String = TempSite.htmlRaw(target, "index.html")
      val link: String = tagContaining(page, """href="//cdn.example/a.png"""")
      assert(!link.contains("internal-link"), link)
      val image: String = tagContaining(page, """src="//cdn.example/a.png"""")
      assert(!image.contains("unresolved-asset"), image)
      val errors: String = TempSite.htmlRaw(target, "errors.html")
      assert(!errors.contains("cdn.example"), errors)
  }

  test("a protocol-relative same-host url is a self-link without internal-link") {
    TempSite.withSite(Map(
      "_site_config.yml" ->
        """title: Same Host
          |description: //domain is a self-link
          |domain: www.alter-rebbe.org
          |author: Test
          |email: test@example.test
          |""".stripMargin,
      "index.md" ->
        """---
          |title: Home
          |---
          |[same](//www.alter-rebbe.org/x)
          |""".stripMargin
    )): (_, target) =>
      val page: String = TempSite.htmlRaw(target, "index.html")
      val link: String = tagContaining(page, """href="//www.alter-rebbe.org/x"""")
      assert(!link.contains("internal-link"), link)
      val errors: String = TempSite.htmlRaw(target, "errors.html")
      assert(errors.contains("spurious external"), errors)
      assert(errors.contains("//www.alter-rebbe.org/x"), errors)
  }

  test("an asset query stays on the rewritten asset URL") {
    TempSite.withSite(Map(
      "_site_config.yml" ->
        """title: Asset Query
          |description: query stays on page links
          |domain: link.test
          |author: Test
          |email: test@link.test
          |""".stripMargin,
      "a.png" -> "png",
      "notes.md" ->
        """---
          |title: Notes
          |---
          |Body.
          |""".stripMargin,
      "index.md" ->
        """---
          |title: Home
          |---
          |![shot](a.png?v=1#fig)
          |[page](notes?v=1)
          |""".stripMargin
    )): (_, target) =>
      val page: String = TempSite.htmlRaw(target, "index.html")
      val image: String = tagContaining(page, """src="/a.png?v=1#fig"""")
      assert(image.contains("?v=1"), image)
      assert(page.contains("""href="/notes.html?v=1""""), page)
      assert(Path.fromHref("a.png?v=1").fileName == "a.png?v=1")
      assert(Path.fromHref("a.png?v=1").extension.isEmpty)
      assert(Path.fromHref("a.png").extension.contains("png"))
  }

  test("an internal page link keeps its query string") {
    TempSite.withSite(Map(
      "_site_config.yml" ->
        """title: Page Query
          |description: query stays on page links
          |domain: link.test
          |author: Test
          |email: test@link.test
          |""".stripMargin,
      "notes.md" ->
        """---
          |title: Notes
          |---
          |Intro.
          |
          |## Alpha
          |
          |Leaf.
          |""".stripMargin,
      "Why?.md" ->
        """---
          |title: Why?
          |---
          |Because.
          |""".stripMargin,
      "index.md" ->
        """---
          |title: Home
          |---
          |[plain](notes?v=1)
          |
          |[html](notes.html?v=2)
          |
          |[source](notes.md?v=3)
          |
          |[frag](notes.html?v=4#Alpha)
          |
          |[[notes?v=5]]
          |
          |[[Why?]]
          |
          |[self](?v=6)
          |
          |[none](notes.html)
          |
          |[[notes?]] has a bare trailing question mark, which is not a query.
          |""".stripMargin
    )): (site, target) =>
      val page: String = TempSite.htmlRaw(target, "index.html")
      assert(page.contains("""href="/notes.html?v=1""""), page)
      assert(page.contains("""href="/notes.html?v=2""""), page)
      assert(page.contains("""href="/notes.html?v=3""""), page)
      assert(page.contains("""href="/notes.html?v=4#Alpha""""), page)
      assert(page.contains("""href="/notes.html?v=5""""), page)
      assert(page.contains("""href="/Why%3F.html""""), page)
      assert(page.contains("""href="/?v=6""""), page)
      assert(page.contains("""href="/notes.html""""), page)
      val bare: String = tagContaining(page, """data-wiki-ref="notes?"""")
      assert(bare.contains("unresolved-link"), bare)
      assert(page.sliding("unresolved-link".length).count(_ == "unresolved-link") == 1, page)
      val home: Page = site.pages.pages.find(_.path.toString == "/index.html").get
      val query: ResolvedLink = resolve("notes.html?v=2#Alpha", None, home).get
      assert(query.query.contains("?v=2"))
      assert(query.url == "/notes.html?v=2#Alpha")
      assert(resolve("notes.html", None, home).get.query.isEmpty)
      assert(resolve("missing?v=1", None, home).isEmpty)
  }

  test("only an internal link gets a generated id") {
    TempSite.withSite(Map(
      "_site_config.yml" ->
        """title: Link Ids
          |description: a backlink needs the id of an internal link only
          |domain: link.test
          |author: Test
          |email: test@link.test
          |""".stripMargin,
      "notes.md" ->
        """---
          |title: Notes
          |---
          |Body.
          |""".stripMargin,
      "index.md" ->
        """---
          |title: Home
          |---
          |[page](notes) and [off](https://example.com/off)
          |""".stripMargin
    )): (_, target) =>
      val page: String = TempSite.htmlRaw(target, "index.html")
      val internal: String = tagContaining(page, """href="/notes.html">page""")
      assert(internal.contains("internal-link"), internal)
      assert(internal.contains("_generated_id"), internal)
      val external: String = tagContaining(page, """href="https://example.com/off"""")
      assert(!external.contains("_generated_id"), external)
  }

  test("an unparseable href stays internal") {
    TempSite.withSite(Map(
      "_site_config.yml" ->
        """title: Unparsed Href
          |description: a space in an href stays internal
          |domain: link.test
          |author: Test
          |email: test@link.test
          |""".stripMargin,
      "index.html" ->
        """<h1>Home</h1>
          |<p><a href="foo bar">Bad</a></p>
          |""".stripMargin
    )): (_, target) =>
      val page: String = TempSite.htmlRaw(target, "index.html")
      val link: String = tagContaining(page, """href="foo bar"""")
      assert(link.contains("internal-link"), link)
      assert(link.contains("unresolved-link"), link)
      val errors: String = TempSite.htmlRaw(target, "errors.html")
      assert(errors.contains("unresolved"), errors)
      assert(errors.contains("foo bar"), errors)
      assert(!errors.contains("spurious external"), errors)
  }

  private def tagContaining(html: String, needle: String): String =
    val at: Int = html.indexOf(needle)
    require(at >= 0, html)
    html.substring(html.lastIndexOf('<', at), html.indexOf('>', at) + 1)
