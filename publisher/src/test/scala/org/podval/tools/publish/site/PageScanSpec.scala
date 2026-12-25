package org.podval.tools.publish.site

import org.podval.tools.publish.markup.PageErrorKind
import org.podval.tools.publish.page.{Page, PostName}
import org.podval.tools.publish.path.Path
import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}
import java.time.LocalDate

final class PageScanSpec extends AnyFunSuite:
  private val files: Map[String, String] = Map(
    "_site_config.yml" ->
      """title: Scan Errors
        |description: scan-time page errors
        |domain: scan.test
        |author: Test
        |email: test@scan.test
        |lang: en
        |""".stripMargin,
    "index.md" -> "Home.\n",
    "pair.html" -> "<p>FROM-HTML</p>\n",
    "pair.md" -> "FROM-MD\n",
    "titled.md" -> "Titled body.\n",
    "titled.yaml" -> "title: From Yaml\n",
    "titled.yml" -> "title: From Yml\n",
    "notes.md" -> "FROM-BESIDE\n",
    "notes/index.md" -> "FROM-INSIDE\n",
    "_posts/index.md" -> "NOT-A-POST\n",
    "_posts/2026-01-02-real.md" -> "REAL-POST\n",
    "_posts/2026-05-02-hello.md" -> "FROM-ORIGINAL\n",
    "_posts/extra/2026-05-02-hello.md" -> "FROM-INTRUDER\n",
    "stray.xml" -> "<nope>FROM-STRAY</nope>\n",
    "broken.xml" -> "<tei><p>FROM-BROKEN\n",
    "ok.xml" ->
      """<TEI>
        |  <teiHeader><fileDesc><titleStmt><title>OK</title></titleStmt></fileDesc></teiHeader>
        |  <text><body><p>FROM-TEI</p></body></text>
        |</TEI>
        |""".stripMargin
  )

  private def withSite(body: (Site, File) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-scan")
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

  private def sources(site: Site): Seq[String] =
    site.pages.pages.flatMap(_.sourcePath.map(_.toString))

  test("two markup files for one name keep the path-sorted file") {
    withSite: (_, target) =>
      val errors: String = html(target, "errors.html")
      val page: String = html(target, "pair.html")
      assert(errors.contains("multiple markup files for pair"), errors)
      assert(errors.contains("/pair.html"), errors)
      assert(errors.contains("/pair.md"), errors)
      assert(errors.contains("""id="duplicate""""), errors)
      assert(page.contains("FROM-HTML"), page)
      assert(!page.contains("FROM-MD"), page)
  }

  test("two sidecars keep the path-sorted file") {
    withSite: (_, target) =>
      val errors: String = html(target, "errors.html")
      val page: String = html(target, "titled.html")
      assert(errors.contains("multiple standalone front-matter files for titled"), errors)
      assert(errors.contains("/titled.yaml"), errors)
      assert(errors.contains("/titled.yml"), errors)
      assert(errors.contains("""id="ambiguous-front-matter""""), errors)
      assert(page.contains("From Yaml"), page)
      assert(!page.contains("From Yml"), page)
  }

  test("an inner directory index wins over the beside-directory file") {
    withSite: (site, target) =>
      val errors: String = html(target, "errors.html")
      val page: String = html(target, "notes/index.html")
      assert(errors.contains("both claim this directory"), errors)
      assert(errors.contains("/notes/index.md"), errors)
      assert(errors.contains("/notes.md"), errors)
      assert(page.contains("FROM-INSIDE"), page)
      assert(!page.contains("FROM-BESIDE"), page)
      assert(!sources(site).contains("/notes.md"))
      assert(!File(target, "notes.html").isFile)
  }

  test("an index in _posts is a file-name error and is not published") {
    withSite: (site, target) =>
      val errors: String = html(target, "errors.html")
      val post: String = html(target, "2026/01/02/real.html")
      assert(errors.contains("index file in a directory that has no page"), errors)
      assert(errors.contains("/_posts/index.md"), errors)
      assert(errors.contains("""id="file-name""""), errors)
      assert(post.contains("REAL-POST"), post)
      assert(!post.contains("NOT-A-POST"), post)
      assert(!sources(site).contains("/_posts/index.md"))
      val listing: File = File(target, "_posts/index.html")
      if listing.isFile then assert(!Files.read(listing).contains("NOT-A-POST"), Files.read(listing))
  }

  test("unknown XML root is an error and malformed XML does not abort") {
    withSite: (_, target) =>
      val errors: String = html(target, "errors.html")
      val ok: String = html(target, "ok.html")
      assert(errors.contains("unknown XML root 'nope'"), errors)
      assert(errors.contains("/stray.xml"), errors)
      assert(errors.contains("""id="unknown-xml""""), errors)
      assert(PageErrorKind.UnknownXml.id == "unknown-xml")
      assert(PageErrorKind.all.contains(PageErrorKind.UnknownXml))
      assert(!File(target, "stray.html").isFile)
      assert(!errors.contains("FROM-STRAY"), errors)
      assert(errors.contains("malformed XML"), errors)
      assert(errors.contains("/broken.xml"), errors)
      assert(ok.contains("FROM-TEI"), ok)
      assert(!File(target, "broken.html").isFile)
  }

  test("scan order is by file name, not directory listing order") {
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-scan-order")
    try
      val dir: File = path.toFile
      Files.write(
        File(dir, "_site_config.yml"),
        """title: Scan Order
          |description: deterministic scan
          |domain: scan-order.test
          |author: Test
          |email: test@scan-order.test
          |lang: en
          |""".stripMargin
      )
      Files.write(File(dir, "index.md"), "Home.\n")
      // Create the later name first. The walk must still visit `alpha` before `zeta`.
      Files.write(
        File(dir, "zeta.md"),
        """---
          |permalink: /same
          |---
          |FROM-ZETA
          |""".stripMargin
      )
      Files.write(
        File(dir, "alpha.md"),
        """---
          |permalink: /same
          |---
          |FROM-ALPHA
          |""".stripMargin
      )
      Files.write(
        File(dir, "_posts/2026-06-01-zeta.md"),
        """---
          |date: 2026-06-01
          |---
          |POST-ZETA
          |""".stripMargin
      )
      Files.write(
        File(dir, "_posts/2026-06-01-alpha.md"),
        """---
          |date: 2026-06-01
          |---
          |POST-ALPHA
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
      val errors: String = html(target, "errors.html")
      assert(errors.contains("Duplicates for the path /same.html"), errors)
      val alias = site.pages.pages.find(_.path == Path("same").html).get
      assert(alias.real.path == Path("alpha").html, alias.real.path.toString)
      val posts: String = html(target, "posts.html")
      val alphaAt: Int = posts.indexOf("/2026/06/01/alpha.html")
      val zetaAt: Int = posts.indexOf("/2026/06/01/zeta.html")
      assert(alphaAt >= 0 && zetaAt >= 0, posts)
      // `Posts.posts` reverses the stable date sort, so the later name lists first.
      assert(zetaAt < alphaAt, posts)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
  }

  test("a second file at an occupied path does not replace the page") {
    withSite: (_, target) =>
      val errors: String = html(target, "errors.html")
      val page: String = html(target, "2026/05/02/hello.html")
      assert(errors.contains("/_posts/extra/2026-05-02-hello.md collides with /2026/05/02/hello.html"), errors)
      assert(page.contains("FROM-ORIGINAL"), page)
      assert(!page.contains("FROM-INTRUDER"), page)
  }

  test("non-UTF-8 markup records not UTF-8 once and still writes the site") {
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-bad-utf8")
    try
      val dir: File = path.toFile
      Files.write(
        File(dir, "_site_config.yml"),
        """title: Bad UTF-8
          |description: D
          |domain: utf8.test
          |author: A
          |email: a@utf8.test
          |""".stripMargin
      )
      Files.write(File(dir, "index.md"), "Home stays.\n")
      NioFiles.write(File(dir, "bad.md").toPath, Array[Byte](0xff.toByte, 0xfe.toByte))
      val target: File = File(dir, "_site")
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(target.getAbsolutePath),
        treatErrorsAsWarnings = true,
        logLevel = Level.WARN
      ))
      site.generate()
      val errors: String = html(target, "errors.html")
      val home: String = html(target, "index.html")
      val bad: String = html(target, "bad.html")
      assert(home.contains("Home stays."), home)
      assert(bad.contains("""class="page-header""""), bad)
      assert(!bad.contains("malformed Markdown"), bad)
      assert(errors.contains("""id="not-utf8""""), errors)
      assert(errors.contains("/bad.md"), errors)
      val recorded: Int = errors.split("not UTF-8 \\(Markdown\\)", -1).length - 1
      assert(recorded == 1, errors)
      assert(!errors.contains("malformed XML (Markdown)"), errors)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
  }

  test("a non-directory on a directory path is Duplicate and parent is None") {
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-directory-claim")
    try
      val dir: File = path.toFile
      Files.write(
        File(dir, "_site_config.yml"),
        """title: Directory Claim
          |description: non-directory occupies a directory path
          |domain: claim.test
          |author: Test
          |email: test@claim.test
          |lang: en
          |""".stripMargin
      )
      Files.write(File(dir, "index.md"), "Home.\n")
      Files.write(
        File(dir, "holder.md"),
        """---
          |title: Holder
          |aliases:
          |  - notes/index
          |---
          |Holder.
          |""".stripMargin
      )
      Files.write(File(dir, "notes/child.md"), "Child.\n")
      val target: File = File(dir, "_site")
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(target.getAbsolutePath),
        treatErrorsAsWarnings = true,
        logLevel = Level.WARN
      ))
      site.generate()
      val errors: String = html(target, "errors.html")
      assert(errors.contains("/notes/child.md collides with /notes/index.html"), errors)
      assert(errors.contains("""id="duplicate""""), errors)
      val occupants: List[Page] = site.pages.pages.filter(_.path.toString == "/notes/index.html")
      assert(occupants.length == 1, site.pages.pages.map(_.path))
      assert(!occupants.head.isDirectory)
      assert(occupants.head.parent.isEmpty)
      val children: List[Page] = site.pages.pages.filter(_.path.toString == "/notes/child.html")
      assert(children.length == 1, site.pages.pages.map(_.path))
      assert(children.head.parent.isEmpty)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
  }

  test("PostName.parse keeps a short stem apart from an unparseable prefix") {
    assert(PostName.parse("2020") == Left("Date is too short"))
    PostName.parse("2020-13-01-note") match
      case Left(failure) =>
        assert(failure.contains("2020-13-01"), failure)
        assert(failure != "Date is too short")
      case Right(parsed) => fail(parsed.toString)
    val day: LocalDate = LocalDate.parse("2020-10-23")
    PostName.parse("2020-10-23") match
      case Right(PostName(date, None)) => assert(date.isEqual(day))
      case other => fail(other.toString)
    PostName.parse("2020-10-23-hello") match
      case Right(PostName(date, Some("hello"))) => assert(date.isEqual(day))
      case other => fail(other.toString)
    assert(PostName.parse("2026-03-29Title").isLeft)
    assert(PostName.parse("2026-03-29x").isLeft)
  }

  test("an unparseable post stem records the parse failure on the errors page") {
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-post-name")
    try
      val dir: File = path.toFile
      Files.write(
        File(dir, "_site_config.yml"),
        """title: Post Names
          |description: unparseable post stem
          |domain: posts.test
          |author: Test
          |email: test@posts.test
          |lang: en
          |""".stripMargin
      )
      Files.write(File(dir, "index.md"), "Home.\n")
      Files.write(File(dir, "_posts/2020-13-01-note.md"), "Bad month.\n")
      Files.write(File(dir, "_posts/2020.md"), "Short.\n")
      val target: File = File(dir, "_site")
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(target.getAbsolutePath),
        treatErrorsAsWarnings = true,
        logLevel = Level.WARN
      ))
      site.generate()
      val errors: String = html(target, "errors.html")
      assert(errors.contains("must start with date: 2020-13-01-note"), errors)
      assert(errors.contains("must start with date: 2020-13-01-note ("), errors)
      assert(errors.contains("2020-13-01"), errors)
      assert(errors.contains("'2020-13-01'"), errors)
      assert(!errors.contains("must start with date: 2020-13-01-note (Date is too short)"), errors)
      assert(errors.contains("Date is too short"), errors)
      assert(errors.contains("must start with date: 2020 (Date is too short)"), errors)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
  }
