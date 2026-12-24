package org.podval.tools.publish.site

import org.podval.tools.publish.page.Page
import org.podval.tools.publish.path.Path
import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class HomeSpec extends AnyFunSuite:
  private def config(home: Option[String], lang: Option[String] = None): String =
    val homeLine: String = home.fold("")(spec => s"home: $spec\n")
    val langLine: String = lang.fold("")(code => s"lang: $code\n")
    s"""title: Home Fixture
       |description: home config tests
       |domain: home.test
       |author: Test
       |email: test@home.test
       |$homeLine$langLine""".stripMargin

  private def withSite(
    home: Option[String],
    files: Map[String, String],
    lang: Option[String] = None
  )(body: (Site, File) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-home")
    try
      val dir: File = path.toFile
      Files.write(File(dir, "_site_config.yml"), config(home, lang))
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
    Files.read(File(target, relative)).replaceAll("\\s+", " ").replace("= ", "=")

  private def dataCitation(page: String): String =
    val key: String = """data-citation=""""
    val at: Int = page.indexOf(key)
    assert(at >= 0, page)
    val start: Int = at + key.length
    page.substring(start, page.indexOf('"', start))

  test("TOC heading follows the site language") {
    withSite(
      home = None,
      lang = Some("ru"),
      files = Map(
        "index.md" ->
          """# Заголовок
            |
            |[TOC]
            |
            |## Раздел
            |
            |Текст.
            |""".stripMargin
      )
    ): (_, target) =>
      val page: String = html(target, "index.html")
      assert(page.contains("Оглавление"), page)
      assert(!page.contains("Table of Contents"), page)
      assert(page.contains("""lang="ru">Оглавление"""), page)
  }

  test("home to a chunked TOC: /index.html refreshes there, no directory listing") {
    withSite(
      home = Some("/doc/index.html"),
      files = Map(
        "doc.md" ->
          """---
            |title: Doc
            |chunk: true
            |chunk-depth: 2
            |---
            |Preamble.
            |
            |## Alpha
            |
            |Leaf.
            |""".stripMargin
      )
    ): (_, target) =>
      val index: String = html(target, "index.html")
      assert(index.toLowerCase.contains("refresh"), index)
      assert(index.contains("/doc/"), index)
      assert(index.contains("""rel="canonical""""), index)
      assert(index.contains("""charset"""), index)
      assert(!index.contains("""class="directory""""), index)
      assert(File(target, "doc.html").isFile)
      val toc: String = html(target, "doc/index.html")
      assert(toc.contains("Preamble"), toc)
      assert(toc.contains("Table of Contents"), toc)
      assert(!toc.contains("""class="citation-copy""""), toc)
      assert(!toc.contains("citation_"), toc)
      assert(!toc.contains("z:itemType"), toc)
      assert(!toc.contains("z:archiveLocation"), toc)
      assert(toc.contains("""name="author" content="Test""""), toc)
      assert(toc.contains(""""author":{"@type":"Person","name":"Test"}"""), toc)
      val doc: String = html(target, "doc.html")
      val alpha: String = html(target, "doc/Alpha.html")
      val sentence: String = "Doc. Home Fixture (home.test). https://home.test/doc.html."
      assert(dataCitation(doc) == sentence, doc)
      assert(dataCitation(alpha) == sentence, alpha)
      assert(alpha.contains("""rel="canonical" href="https://home.test/doc/Alpha.html""""), alpha)
      assert(alpha.contains("""name="citation_public_url" content="https://home.test/doc.html""""), alpha)
      assert(alpha.contains("""name="citation_title" content="Doc""""), alpha)
      assert(alpha.contains("""name="z:itemType" content="webpage""""), alpha)
      assert(!alpha.contains("""name="citation_public_url" content="https://home.test/doc/Alpha.html""""), alpha)
      assert(!alpha.contains("z:archiveLocation"), alpha)
      assert(!alpha.contains("citation_journal_title"), alpha)
  }

  test("home to an unchunked page refreshes to that page") {
    withSite(
      home = Some("/about.html"),
      files = Map(
        "about.md" ->
          """---
            |title: About
            |---
            |Hello.
            |""".stripMargin,
        "note.md" ->
          """---
            |title: Sibling
            |---
            |A note.
            |""".stripMargin
      )
    ): (site, target) =>
      val index: String = html(target, "index.html")
      assert(index.toLowerCase.contains("refresh"), index)
      assert(index.contains("/about.html"), index)
      assert(!index.contains("""class="directory""""), index)
      val indexPage: Page = site.pages.pages.find(_.path == Path("index").html).get
      assert(indexPage.isAlias)
      val about: Page = site.pages.pages.find(_.path == Path("about").html).get
      val resolved = site.pages.resolve("/index.html", None, about).get
      assert(resolved.page eq indexPage)
      val aboutHtml: String = html(target, "about.html")
      assert(aboutHtml.contains("<title>Home Fixture</title>"), aboutHtml)
      assert(aboutHtml.contains(""""@type":"WebSite""""), aboutHtml)
      assert(!aboutHtml.contains("""class="citation-copy""""), aboutHtml)
      assert(!aboutHtml.contains("citation_"), aboutHtml)
      assert(!aboutHtml.contains("z:"), aboutHtml)
      val noteHtml: String = html(target, "note.html")
      assert(dataCitation(noteHtml) == "Sibling. Home Fixture (home.test). https://home.test/note.html.", noteHtml)
  }

  test("an ordinary note is cited when no home is configured") {
    withSite(
      home = None,
      files = Map(
        "note.md" ->
          """---
            |title: Sibling
            |---
            |A note.
            |""".stripMargin
      )
    ): (_, target) =>
      val noteHtml: String = html(target, "note.html")
      assert(dataCitation(noteHtml) == "Sibling. Home Fixture (home.test). https://home.test/note.html.", noteHtml)
  }

  test("home cannot coexist with an authored index") {
    withSite(
      home = Some("/about.html"),
      files = Map(
        "index.md" ->
          """---
            |title: Home
            |---
            |Listing.
            |""".stripMargin,
        "about.md" ->
          """---
            |title: About
            |---
            |Hello.
            |""".stripMargin
      )
    ): (_, target) =>
      val errors: String = html(target, "errors.html")
      assert(errors.contains("cannot coexist with an authored index"), errors)
      val index: String = html(target, "index.html")
      assert(index.contains("Listing"), index)
      assert(!index.toLowerCase.contains("refresh"), index)
  }

  test("home cannot coexist with a pass-through index") {
    withSite(
      home = Some("/about.html"),
      files = Map(
        "index.html" -> "<!DOCTYPE html><html><body>landing</body></html>\n",
        "index.yml" -> "asset: true\n",
        "about.md" ->
          """---
            |title: About
            |---
            |Hello.
            |""".stripMargin
      )
    ): (_, target) =>
      val errors: String = html(target, "errors.html")
      assert(errors.contains("cannot coexist with an authored index"), errors)
      val index: String = Files.read(File(target, "index.html"))
      assert(index.contains("landing"), index)
      assert(!index.toLowerCase.contains("refresh"), index)
  }

  test("missing home target is recorded") {
    withSite(
      home = Some("/nope.html"),
      files = Map(
        "about.md" ->
          """---
            |title: About
            |---
            |Hello.
            |""".stripMargin
      )
    ): (_, target) =>
      val errors: String = html(target, "errors.html")
      assert(errors.contains("home page not found"), errors)
      assert(errors.contains("/nope.html") || errors.contains("nope"), errors)
  }
