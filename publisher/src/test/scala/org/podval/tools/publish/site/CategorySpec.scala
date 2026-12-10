package org.podval.tools.publish.site

import org.podval.tools.publish.markup.{CategoryTarget, WikiLink}
import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class CategorySpec extends AnyFunSuite:
  private def withSite(files: Map[String, String])(body: (Site, File) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-categories")
    try
      val dir: File = path.toFile
      files.foreach: (relative, content) =>
        Files.write(File(dir, relative), content)
      val target: File = File(dir, "_site")
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(target.getAbsolutePath),
        treatErrorsAsWarnings = false,
        logLevel = Level.WARN
      ))
      site.generate()
      body(site, target)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))

  private val config: String =
    """title: Category Fixture
      |description: category tests
      |domain: categories.test
      |author: Test
      |email: test@categories.test
      |graph:
      |  enabled: true
      |""".stripMargin

  private def note(categories: String, body: String): String =
    s"""---
       |$categories
       |---
       |$body
       |""".stripMargin

  private def html(target: File, relative: String): String =
    val file: File = File(target, relative)
    assert(file.isFile, s"missing $relative under $target")
    Files.read(file)

  private def between(page: String, startMarker: String, endMarker: String): String =
    val start: Int = page.indexOf(startMarker)
    assert(start >= 0, s"missing $startMarker in $page")
    val end: Int = page.indexOf(endMarker, start + startMarker.length)
    assert(end >= 0, s"missing $endMarker after $startMarker")
    page.substring(start, end)

  test("category value keeps the wiki target and drops a display alias") {
    assert(CategoryTarget.decode("[[Books]]").contains(CategoryTarget.Ref("[[Books]]", "Books")))
    assert(CategoryTarget.decode("[[Books|library]]").contains(CategoryTarget.Ref("[[Books|library]]", "Books")))
    assert(CategoryTarget.decode("  Books  ").contains(CategoryTarget.Ref("  Books  ", "Books")))
    assert(CategoryTarget.decode("[[Books#Favorites]]").contains(CategoryTarget.Ref("[[Books#Favorites]]", "Books#Favorites")))
    assert(CategoryTarget.decode("![[Books]]").contains(CategoryTarget.Ref("![[Books]]", "Books")))
    assert(CategoryTarget.decode("![[Books|library]]").contains(CategoryTarget.Ref("![[Books|library]]", "Books")))
    assert(CategoryTarget.decode("").isEmpty)
    assert(CategoryTarget.decode("   ").isEmpty)
    assert(CategoryTarget.decode("[[]]").contains(CategoryTarget.Unparsed("[[]]")))
    assert(CategoryTarget.decode("![[]]").contains(CategoryTarget.Unparsed("![[]]")))
    val transcluded: WikiLink.Target = WikiLink.parseTarget("![[Note]]").get
    assert(transcluded.transclude)
    assert(transcluded.ref == "Note")
    assert(transcluded.title.isEmpty)
    val labeled: WikiLink.Target = WikiLink.parseTarget("[[Note|label]]").get
    assert(!labeled.transclude)
    assert(labeled.ref == "Note")
    assert(labeled.title.contains("label"))
    assert(WikiLink.parseTarget("Note").isEmpty)
  }

  test("a category value ![[Note]] resolves") {
    withSite(Map(
      "_site_config.yml" -> config,
      "index.md" -> "Home.\n",
      "Note.md" -> "The note.\n",
      "Amy.md" -> note(
        """categories:
          |  - "![[Note]]"
          |""".stripMargin,
        "Amy.\n"
      )
    )): (_, target) =>
      val members: String = between(html(target, "Note.html"), "category-members", "</article>")
      assert(members.contains("Amy"), members)
      val amy: String = between(html(target, "Amy.html"), "page-meta", "page-body")
      assert(amy.contains("href=\"/Note.html\""), amy)
      assert(!amy.contains("![[Note]]"), amy)
  }

  test("membership lists authored hubs, chips, graph links, and drops base embeds") {
    withSite(Map(
      "_site_config.yml" -> config,
      "index.md" -> "Home.\n",
      "Books.md" -> note(
        """categories:
          |  - "[[Books]]"
          |""".stripMargin,
        """Shelf notes.
          |
          |![[Books.base#Favorites]]
          |
          |Still here.
          |""".stripMargin
      ),
      "Movies.md" -> "Films.\n",
      "Amy.md" -> note(
        """tags:
          |  - to-read
          |categories:
          |  - "[[Books]]"
          |  - "[[Books]]"
          |""".stripMargin,
        "Amy on books.\n"
      ),
      "Zed.md" -> note(
        """categories:
          |  - Books
          |""".stripMargin,
        "Zed on books.\n"
      ),
      "Alias.md" -> note(
        """categories:
          |  - "[[Books|library]]"
          |""".stripMargin,
        "Alias on books.\n"
      ),
      "Fragment.md" -> note(
        """categories:
          |  - "[[Books#nope]]"
          |""".stripMargin,
        "Fragment on books.\n"
      ),
      "Both.md" -> note(
        """categories:
          |  - "[[Books]]"
          |  - "[[Movies]]"
          |""".stripMargin,
        "See [[Movies]].\n"
      ),
      "Mention.md" -> "See [[Books]].\n",
      "Missing.md" -> note(
        """categories:
          |  - "[[No Such]]"
          |""".stripMargin,
        "Missing hub.\n"
      ),
      "References/Blade.md" -> note(
        """categories:
          |  - "[[Movies]]"
          |""".stripMargin,
        "Blade.\n"
      )
    )): (_, target) =>
      val books: String = html(target, "Books.html")
      val members: String = between(books, "category-members", "</article>")
      assert(books.contains("Shelf notes."), books)
      assert(books.contains("Still here."), books)
      assert(!books.contains("Books.base"), books)
      assert(!books.contains("Favorites"), books)
      assert(members.contains("Alias"), members)
      assert(members.contains("Amy"), members)
      assert(members.contains("Both"), members)
      assert(members.contains("Fragment"), members)
      assert(members.contains("Zed"), members)
      assert(!members.contains("Mention"), members)
      assert(!members.contains("Blade"), members)
      assert(!members.contains("href=\"/Books.html\""), members)
      assert(members.indexOf("Alias") < members.indexOf("Amy"), members)
      assert(members.indexOf("Amy") < members.indexOf("Both"), members)
      assert(members.indexOf("Both") < members.indexOf("Fragment"), members)
      assert(members.indexOf("Fragment") < members.indexOf("Zed"), members)
      assert(members.split("page-ref").length - 1 == 5, members)

      val movies: String = between(html(target, "Movies.html"), "category-members", "</article>")
      assert(movies.contains("Blade"), movies)
      assert(movies.contains("Both"), movies)
      assert(!movies.contains("Amy"), movies)
      assert(movies.indexOf("Blade") < movies.indexOf("Both"), movies)

      val amy: String = html(target, "Amy.html")
      val amyHeader: String = between(amy, "page-meta", "page-body")
      assert(amyHeader.split("page-category").length - 1 == 1, amyHeader)
      assert(amyHeader.contains("href=\"/Books.html\""), amyHeader)
      assert(amyHeader.contains("page-tag"), amyHeader)
      assert(amyHeader.contains("to-read"), amyHeader)

      val alias: String = between(html(target, "Alias.html"), "page-meta", "page-body")
      assert(alias.contains("href=\"/Books.html\""), alias)
      assert(!alias.contains("library"), alias)

      val both: String = between(html(target, "Both.html"), "page-header", "page-body")
      assert(both.indexOf("href=\"/Books.html\"") < both.indexOf("href=\"/Movies.html\""), both)

      assert(books.contains("class=\"backlinks\""), books)
      assert(between(books, "class=\"backlinks\"", "</main>").contains("Mention"), books)

      assert(!html(target, "index.html").contains("category-members"))
      assert(!File(target, "No Such.html").exists)

      val errors: String = html(target, "errors.html")
      assert(errors.contains("unresolved category '[[No Such]]'"), errors)
      assert(!errors.contains("Books.base"), errors)
      assert(!errors.contains("unresolved transclusion"), errors)

      val graph: String = html(target, "graph.json")
      val bothMovies: String = """"source":"/Both.html","target":"/Movies.html","kind":"link""""
      assert(graph.split(java.util.regex.Pattern.quote(bothMovies), -1).length - 1 == 1, graph)
      assert(graph.contains(""""source":"/Amy.html","target":"/Books.html","kind":"link""""), graph)
      assert(graph.contains(""""source":"/Mention.html","target":"/Books.html","kind":"link""""), graph)
      assert(!graph.contains(""""source":"/Books.html","target":"/Books.html""""), graph)
  }

  test("categories and tags on the year file list the year page and do not chip its header") {
    withSite(Map(
      "_site_config.yml" ->
        """title: Category Fixture
          |description: category tests
          |domain: categories.test
          |author: Test
          |email: test@categories.test
          |lang: en
          |""".stripMargin,
      "_terms.xml" ->
        """<?xml version="1.0" encoding="UTF-8"?>
          |<Terms>
          |  <term id="archive" selector="yes">
          |    <name lang="en" n="archive" plural="archives"/>
          |  </term>
          |</Terms>
          |""".stripMargin,
      "archive.xml" ->
        """<store>
          |  <by selector="archive">
          |    <file>case.xml</file>
          |  </by>
          |</store>
          |""".stripMargin,
      "archive/case.xml" ->
        """<collection n="1">
          |  <title>Case</title>
          |</collection>
          |""".stripMargin,
      "archive/case/doc.xml" ->
        """<TEI>
          |  <teiHeader><fileDesc><titleStmt><title>Doc</title></titleStmt></fileDesc></teiHeader>
          |  <text><body><p>doc</p></body></text>
          |</TEI>
          |""".stripMargin,
      "archive-years.md" ->
        """---
          |categories:
          |  - "[[Hub]]"
          |tags:
          |  - year-tag
          |---
          |Year prose.
          |""".stripMargin,
      "Hub.md" ->
        """---
          |title: Hub
          |---
          |Hub.
          |""".stripMargin
    )): (_, target) =>
      val year: String = html(target, "archive-years.html")
      val h1At: Int = year.indexOf("<h1")
      assert(h1At >= 0, year)
      val h1: String = year.substring(h1At, year.indexOf("</h1>", h1At))
      assert(!h1.contains("page-category"), h1)
      assert(!year.contains("page-category"), year)
      assert(!year.contains("page-tag"), year)
      assert(!year.contains("page-meta"), year)
      val members: String = between(html(target, "Hub.html"), "category-members", "</article>")
      assert(members.split("/archive-years.html").length - 1 == 1, members)
      val tags: String = html(target, "tags.html")
      assert(tags.contains("year-tag"), tags)
      assert(tags.contains("/archive-years.html"), tags)
  }
