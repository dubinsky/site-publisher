package org.podval.tools.publish.site

import org.podval.tools.publish.page.Posts
import org.podval.tools.publish.path.Path
import org.podval.tools.publish.markup.FrontMatter
import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}
import java.time.LocalDate

final class PermalinkSpec extends AnyFunSuite:
  private def withSite(files: Map[String, String])(body: (Site, File) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-permalink")
    try
      val dir: File = path.toFile
      Files.write(
        File(dir, "_site_config.yml"),
        """title: Permalink Fixture
          |description: permalink and post tests
          |domain: permalink.test
          |author: Test
          |email: test@permalink.test
          |""".stripMargin
      )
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

  private val files: Map[String, String] = Map(
    "index.md" -> "Home.\n",
    "about.md" ->
      """---
        |permalink: /about-page
        |---
        |About.
        |""".stripMargin,
    "notes/custom.md" ->
      """---
        |title: Custom Post
        |description: From a permalink
        |permalink: /2026/09/01/custom-name
        |---
        |Hello custom.
        |""".stripMargin,
    "notes/same-name.md" ->
      """---
        |title: Same Name
        |description: Auto post
        |post: true
        |date: 2026-05-02
        |---
        |Hello auto.
        |""".stripMargin,
    "notes/relative.md" ->
      """---
        |permalink: not-absolute
        |---
        |Relative.
        |""".stripMargin,
    "notes/dated.md" ->
      """---
        |permalink: 2026/09/01/not-absolute
        |---
        |Dated relative.
        |""".stripMargin,
    "_posts/2026-08-01-hello.md" -> "Hello from a directory post.\n",
    "notes/dotted.md" ->
      """---
        |permalink: /notes/v1.2b
        |---
        |Dotted permalink.
        |""".stripMargin,
    "notes/titled.md" ->
      """---
        |title: Titled Post
        |post: true
        |post-title: Scala 3.5 notes
        |date: 2026-07-04
        |---
        |Dotted post title.
        |""".stripMargin
  )

  test("absolute permalink, auto-post, and _posts are posts; a relative permalink is an error") {
    withSite(files): (site, target) =>
      val custom = site.pages.pages.find(_.path == Path("notes", "custom").html).get
      assert(custom.isPost)
      assert(custom.postDate.isEmpty)
      assert(custom.date.map(_.localDate).contains(LocalDate.parse("2026-09-01")))
      val auto = site.pages.pages.find(_.path == Path("notes", "same-name").html).get
      assert(auto.isPost)
      assert(auto.postDate.isEmpty)
      assert(auto.date.map(_.localDate).contains(LocalDate.parse("2026-05-02")))
      val autoAlias = site.pages.pages.find(_.path == Path("2026", "05", "02", "same-name").html).get
      assert(autoAlias.postDate.contains(LocalDate.parse("2026-05-02")))
      val directory = site.pages.pages.find(_.path == Path("2026", "08", "01", "hello").html).get
      assert(directory.isPost)
      assert(directory.postDate.contains(LocalDate.parse("2026-08-01")))
      val about = site.pages.pages.find(_.path == Path("about").html).get
      assert(!about.isPost)
      val relative = site.pages.pages.find(_.path == Path("notes", "relative").html).get
      assert(!relative.isPost)
      val relativeHtml: String = html(target, "notes/relative.html")
      assert(relativeHtml.contains("Relative."), relativeHtml)
      // String alias joins the source directory. A permalink path is from the site root.
      assert(!site.pages.pages.exists(_.path == Path("notes", "not-absolute").html))
      assert(!File(target, "notes/not-absolute.html").isFile)
      assert(!site.pages.pages.exists(_.path == Path("not-absolute").html))
      assert(!File(target, "not-absolute.html").isFile)
      val dated = site.pages.pages.find(_.path == Path("notes", "dated").html).get
      assert(!dated.isPost)
      val datedHtml: String = html(target, "notes/dated.html")
      assert(datedHtml.contains("Dated relative."), datedHtml)
      assert(!site.pages.pages.exists(_.path == Path("2026", "09", "01", "not-absolute").html))
      assert(!File(target, "2026/09/01/not-absolute.html").isFile)
      assert(!site.pages.pages.exists(_.path == Path("notes", "2026", "09", "01", "not-absolute").html))
      assert(!File(target, "notes/2026/09/01/not-absolute.html").isFile)

      val refresh: String = html(target, "2026/09/01/custom-name.html")
      assert(refresh.toLowerCase.contains("refresh"), refresh)
      assert(refresh.contains("/notes/custom.html"), refresh)
      val autoRefresh: String = html(target, "2026/05/02/same-name.html")
      assert(autoRefresh.contains("/notes/same-name.html"), autoRefresh)
      val aboutRefresh: String = html(target, "about-page.html")
      assert(aboutRefresh.contains("/about.html"), aboutRefresh)
      val dottedRefresh: String = html(target, "notes/v1.2b.html")
      assert(dottedRefresh.contains("/notes/dotted.html"), dottedRefresh)
      assert(!File(target, "notes/v1.html").isFile)
      val titledRefresh: String = html(target, "2026/07/04/Scala 3.5 notes.html")
      assert(titledRefresh.contains("/notes/titled.html"), titledRefresh)
      assert(!File(target, "2026/07/04/Scala 3.html").isFile)

      val posts: String = html(target, "posts.html")
      assert(posts.contains("/notes/custom.html"), posts)
      assert(posts.contains("Custom Post"), posts)
      assert(posts.contains("From a permalink"), posts)
      assert(posts.contains("/notes/same-name.html"), posts)
      assert(posts.contains("Same Name"), posts)
      assert(posts.contains("Auto post"), posts)
      assert(posts.contains("/2026/08/01/hello.html"), posts)
      assert(!posts.contains("/2026/09/01/custom-name.html"), posts)
      assert(!posts.contains("/2026/05/02/same-name.html"), posts)
      assert(!posts.contains("/about.html"), posts)
      assert(posts.split("/notes/same-name.html").length - 1 == 1, posts)

      val customHtml: String = html(target, "notes/custom.html")
      assert(customHtml.contains("BlogPosting"), customHtml)
      val errors: String = html(target, "errors.html")
      assert(errors.contains("id=\"permalink\""), errors)
      assert(errors.split("permalink must be absolute: not-absolute").length - 1 == 1, errors)
      assert(errors.split("permalink must be absolute: 2026/09/01/not-absolute").length - 1 == 1, errors)
      assert(!errors.contains("id=\"malformed-front-matter\""), errors)
      assert(!errors.contains("malformed frontmatter:"), errors)
  }

  test("Posts.date agrees with the path Posts.path just built") {
    val day: LocalDate = LocalDate.parse("2026-06-01")
    assert(Posts.date(Posts.path(day, "slug")).contains(day))
    assert(Posts.date(Path("2026", "13", "40", "slug")).isEmpty)
  }

  test("permalink decodes absolute, relative, and blank") {
    val relative: FrontMatter = FrontMatter.parse(Some("permalink: not-absolute\n")).toOption.get
    assert(relative.permalink.isEmpty)
    assert(relative.permalinkError.contains(FrontMatter.PermalinkRead.Relative("not-absolute")))
    assert(!relative.write.contains("not-absolute"), relative.write)
    val spaced: FrontMatter = FrontMatter.parse(Some("permalink: \"  not-absolute  \"\n")).toOption.get
    assert(spaced.permalink.isEmpty)
    assert(spaced.permalinkError.contains(FrontMatter.PermalinkRead.Relative("not-absolute")))
    val absolute: FrontMatter = FrontMatter.parse(Some("permalink: /about.html\n")).toOption.get
    val path: Path = Path.root.resolveAlias("/about.html")
    assert(absolute.permalink.contains(path))
    assert(absolute.permalinkError.isEmpty)
    val written: String = absolute.write
    assert(written.contains("permalink:"), written)
    assert(written.contains("/about.html"), written)
    val blank: FrontMatter = FrontMatter.parse(Some("title: Hello\npermalink: \"\"\n")).toOption.get
    assert(blank.title.contains("Hello"))
    assert(blank.permalink.isEmpty)
    assert(blank.permalinkError.isEmpty)
    val spaces: FrontMatter = FrontMatter.parse(Some("permalink: \"   \"\n")).toOption.get
    assert(spaces.permalink.isEmpty)
    assert(spaces.permalinkError.isEmpty)
  }

  test("permalink /about.html publishes /about.html, not /about.html.html") {
    withSite(Map(
      "index.md" -> "Home.\n",
      "page.md" ->
        """---
          |permalink: /about.html
          |---
          |About.
          |""".stripMargin
    )): (_, target) =>
      assert(File(target, "about.html").isFile)
      assert(!File(target, "about.html.html").isFile)
      val refresh: String = html(target, "about.html")
      assert(refresh.contains("/page.html"), refresh)
  }
