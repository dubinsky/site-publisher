package org.podval.tools.publish.site

import org.podval.tools.publish.page.{MarkupPage, Page}
import org.podval.tools.publish.path.UrlPath
import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class MarkdownFileLinkSpec extends AnyFunSuite:
  private val config: String =
    """title: Markdown File Link Fixture
      |description: md and markdown source-file links
      |domain: md-link.test
      |author: Test
      |email: test@md-link.test
      |""".stripMargin

  private def withSite(
    files: Seq[(String, String)],
    prepare: File => Unit = _ => ()
  )(body: (Site, File) => Unit): Unit =
    val outer: NioPath = NioFiles.createTempDirectory("site-publisher-md-link")
    val dir: File = File(outer.toFile, "site")
    dir.mkdirs()
    try
      Files.write(File(dir, "_site_config.yml"), config)
      files.foreach: (relative, content) =>
        Files.write(File(dir, relative), content)
      prepare(dir)
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(File(dir, "_site").getAbsolutePath),
        treatErrorsAsWarnings = true,
        logLevel = Level.WARN
      ))
      site.generate()
      body(site, dir)
    finally
      NioFiles.walk(outer).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))

  private def source(dir: File, relative: String): String =
    Files.read(File(dir, relative))

  private def html(dir: File, relative: String): String =
    val file: File = File(File(dir, "_site"), relative)
    assert(file.isFile, s"missing $relative")
    Files.read(file).replaceAll("\\s+", " ").replace("= ", "=")

  private def pageHtml(dir: File, page: Page): String =
    html(dir, page.path.toString.drop(1))

  private def sourcePage(site: Site, segments: Seq[String], extension: String = "md"): Page =
    site.pages.pages.find(_.sourcePath.exists(path =>
      path.path == segments && path.extension.contains(extension)
    )).getOrElse(fail(s"no $extension page ${segments.mkString("/")}"))

  private def tagContaining(page: String, needle: String): String =
    val at: Int = page.indexOf(needle)
    assert(at >= 0, page)
    page.substring(page.lastIndexOf('<', at), page.indexOf('>', at) + 1)

  private def anchorByText(page: String, text: String): String =
    val needle: String = s">$text</a>"
    val at: Int = page.indexOf(needle)
    assert(at >= 0, page)
    page.substring(page.lastIndexOf('<', at), at + needle.length)

  private def pageBody(page: String): String =
    val at: Int = page.indexOf("""class="page-body"""")
    assert(at >= 0, page)
    page.substring(at, page.indexOf("</article>", at))

  private val mainFiles: Seq[(String, String)] = Seq(
    "index.md" -> "Home.\n",
    "notes/SystemAdministration/index.md" ->
      """[Home Assistant](Home%20Assistant.md)
        |
        |[Missing heading](Home%20Assistant.md#no-such)
        |
        |[Cafe](Caf%C3%A9.md)
        |""".stripMargin,
    "notes/SystemAdministration/Home Assistant.md" -> "Assistant body.\n",
    "notes/SystemAdministration/Café.md" -> "Cafe body.\n",
    ".obsidian/daily-notes.json" -> """{"folder":"days"}""",
    "days/2026-04-12.md" -> "Yesterday.\n",
    "days/2026-04-13.md" ->
      """[yesterday](./2026-04-12.md)
        |
        |[abs](/days/2026-04-12.md)
        |
        |[written](/2026/04/12/index.md)
        |
        |[up](../notes/up.md)
        |""".stripMargin,
    "notes/up.md" -> "Up body.\n",
    "2026/04/notes/up.md" -> "PublishedDirBody\n",
    "notes/sib.md" -> "Notes sib.\n",
    "notes/custom.md" ->
      """---
        |permalink: /2026/09/01/custom-name
        |---
        |[sib](./sib.md)
        |""".stripMargin,
    "notes/child.md" ->
      """ChildBody
        |
        |[sib](./sib.md)
        |""".stripMargin,
    "other/sib.md" -> "OtherSibBody\n",
    "other/host.md" -> "![[notes/child]]\n",
    "events/index.md" -> "[announcement](seminar-2014/announcement.md)\n",
    "events/seminar-2014/announcement.md" -> "Announced 2014.\n",
    "events/seminar-2015/announcement.md" -> "Announced 2015.\n",
    "notes/Note.md" -> "Note body.\n",
    "notes/sibling.md" -> "Sibling body.\n",
    "notes/plain.md" -> "[html](./sibling.html)\n",
    "note.md" -> "Root note.\n",
    "checks.md" ->
      """[missing](Missing.md)
        |
        |[query](note.md?x=1)
        |
        |[off](https://example.com/a.md)
        |
        |[note](Note)
        |
        |![pic](note.md)
        |""".stripMargin,
    "nested/index.md" ->
      """[in](folder%2ffile.md)
        |
        |[out](%2e%2e%2f%2e%2e%2fsecret.md)
        |""".stripMargin,
    "nested/folder/file.md" -> "Nested file.\n"
  )

  test("a markdown file link resolves from the linking file") {
    withSite(mainFiles, dir =>
      Files.write(File(dir.getParentFile, "secret.md"), "OutsideSecretBody\n")
    ): (site, dir) =>
      val adminSource: String = source(dir, "notes/SystemAdministration/index.md")
      assert(adminSource.contains("Home%20Assistant.md"))
      assert(adminSource.contains("Home%20Assistant.md#no-such"))
      assert(adminSource.contains("Caf%C3%A9.md"))
      val admin: Page =
        sourcePage(site, Seq("notes", "SystemAdministration", "index"))
      val assistant = sourcePage(site, Seq("notes", "SystemAdministration", "Home Assistant"))
      val cafe = sourcePage(site, Seq("notes", "SystemAdministration", "Café"))
      val adminHtml: String = pageHtml(dir, admin)
      assert(
        adminHtml.contains(s"""href="${UrlPath.encodePath(assistant.publishedPath.toString)}""""),
        adminHtml
      )
      assert(!adminHtml.contains("#no-such"), adminHtml)
      assert(adminHtml.contains(s"""href="${cafe.publishedPath}""""), adminHtml)
      assert(site.backLinks.all.exists(link =>
        link.from == admin && link.to.page == assistant
      ))

      val todaySource: String = source(dir, "days/2026-04-13.md")
      assert(todaySource.contains("./2026-04-12.md"))
      assert(todaySource.contains("/days/2026-04-12.md"))
      assert(todaySource.contains("/2026/04/12/index.md"))
      assert(todaySource.contains("../notes/up.md"))
      val today = sourcePage(site, Seq("days", "2026-04-13"))
      val yesterday = sourcePage(site, Seq("days", "2026-04-12"))
      assert(yesterday.publishedPath.toString == "/2026/04/12/index.html")
      assert(yesterday.sourcePath.exists(_.path == Seq("days", "2026-04-12")))
      assert(today.publishedPath.toString == "/2026/04/13/index.html")
      assert(today.sourcePath.exists(_.path == Seq("days", "2026-04-13")))
      val todayHtml: String = pageHtml(dir, today)
      assert(!todayHtml.contains("./2026-04-12.md"), todayHtml)
      assert(!todayHtml.contains("2026/04/13/2026-04-12"), todayHtml)
      val yesterdayLink: String = anchorByText(todayHtml, "yesterday")
      assert(yesterdayLink.contains("""href="/2026/04/12/index.html""""), yesterdayLink)
      assert(!yesterdayLink.contains("unresolved-link"), yesterdayLink)
      val absoluteLink: String = anchorByText(todayHtml, "abs")
      assert(absoluteLink.contains("""href="/2026/04/12/index.html""""), absoluteLink)
      assert(!absoluteLink.contains("unresolved-link"), absoluteLink)
      assert(!absoluteLink.contains("/days/2026-04-12.md"), absoluteLink)
      val written: String = tagContaining(todayHtml, """href="/2026/04/12/index.md"""")
      assert(written.contains("unresolved-link"), written)
      assert(site.backLinks.all.exists(link => link.from == today && link.to.page == yesterday))
      val up = sourcePage(site, Seq("notes", "up"))
      val publishedDir = sourcePage(site, Seq("2026", "04", "notes", "up"))
      val upLink: String = anchorByText(todayHtml, "up")
      assert(upLink.contains(s"""href="${up.publishedPath}""""), upLink)
      assert(!upLink.contains("unresolved-link"), upLink)
      assert(!upLink.contains(publishedDir.publishedPath.toString), upLink)
      assert(!todayHtml.contains("../notes/up.md"), todayHtml)
      assert(!todayHtml.contains("PublishedDirBody"), todayHtml)
      assert(site.backLinks.all.exists(link => link.from == today && link.to.page == up))

      val customSource: String = source(dir, "notes/custom.md")
      assert(customSource.contains("./sib.md"))
      val custom = sourcePage(site, Seq("notes", "custom"))
      val notesSib = sourcePage(site, Seq("notes", "sib"))
      assert(custom.path.toString == "/notes/custom.html")
      assert(pageHtml(dir, custom).contains(s"""href="${notesSib.publishedPath}""""))
      assert(html(dir, "2026/09/01/custom-name.html").contains("/notes/custom.html"))

      val eventsSource: String = source(dir, "events/index.md")
      assert(eventsSource.contains("seminar-2014/announcement.md"))
      val events = sourcePage(site, Seq("events", "index"))
      val announced = sourcePage(site, Seq("events", "seminar-2014", "announcement"))
      val otherYear = sourcePage(site, Seq("events", "seminar-2015", "announcement"))
      val eventsHtml: String = pageHtml(dir, events)
      assert(eventsHtml.contains(s"""href="${announced.publishedPath}""""), eventsHtml)
      assert(!eventsHtml.contains(s"""href="${otherYear.publishedPath}""""), eventsHtml)

      val checksSource: String = source(dir, "checks.md")
      assert(checksSource.contains("Missing.md"))
      assert(checksSource.contains("note.md?x=1"))
      assert(checksSource.contains("https://example.com/a.md"))
      assert(checksSource.contains("[note](Note)"))
      assert(checksSource.contains("![pic](note.md)"))
      val checks = sourcePage(site, Seq("checks"))
      val checksHtml: String = pageHtml(dir, checks)
      val missing: String = tagContaining(checksHtml, """href="Missing.md"""")
      assert(missing.contains("unresolved-link"), missing)
      val query: String = tagContaining(checksHtml, "note.md?x=1")
      assert(query.contains("unresolved-link"), query)
      assert(query.contains("""href="note.md?x=1""""), query)
      val off: String = tagContaining(checksHtml, "https://example.com/a.md")
      assert(off.contains("""href="https://example.com/a.md""""), off)
      assert(!off.contains("internal-link"), off)
      val note = sourcePage(site, Seq("notes", "Note"))
      assert(checksHtml.contains(s"""href="${note.publishedPath}""""), checksHtml)
      assert(checksHtml.contains("""src="note.md""""), checksHtml)
      assert(!checksHtml.contains("""src="/note.html""""), checksHtml)
      assert(!checksHtml.contains("""src="note.html""""), checksHtml)
      val errors: String = html(dir, "errors.html")
      assert(errors.contains("""id="unresolved""""), errors)
      assert(errors.contains("Missing.md"), errors)
      assert(errors.contains("note.md?x=1"), errors)

      val plainSource: String = source(dir, "notes/plain.md")
      assert(plainSource.contains("./sibling.html"))
      val plain = sourcePage(site, Seq("notes", "plain"))
      val sibling = sourcePage(site, Seq("notes", "sibling"))
      val plainHtml: String = pageHtml(dir, plain)
      val htmlLink: String = tagContaining(plainHtml, s"""href="${sibling.publishedPath}"""")
      assert(!htmlLink.contains("unresolved-link"), htmlLink)

      val nestedSource: String = source(dir, "nested/index.md")
      assert(nestedSource.contains("folder%2ffile.md"))
      assert(nestedSource.contains("%2e%2e%2f%2e%2e%2fsecret.md"))
      val outside: String = Files.read(File(dir.getParentFile, "secret.md"))
      assert(outside.contains("OutsideSecretBody"))
      val nested = sourcePage(site, Seq("nested", "index"))
      val nestedFile = sourcePage(site, Seq("nested", "folder", "file"))
      val nestedHtml: String = pageHtml(dir, nested)
      assert(nestedHtml.contains(s"""href="${nestedFile.publishedPath}""""), nestedHtml)
      val escaped: String = tagContaining(nestedHtml, "%2e%2e%2f%2e%2e%2fsecret.md")
      assert(escaped.contains("unresolved-link"), escaped)
      assert(!nestedHtml.contains("OutsideSecretBody"), nestedHtml)

      val childSource: String = source(dir, "notes/child.md")
      assert(childSource.contains("./sib.md"))
      val hostSource: String = source(dir, "other/host.md")
      assert(hostSource.contains("![[notes/child]]"))
      val otherSib = sourcePage(site, Seq("other", "sib"))
      val host = sourcePage(site, Seq("other", "host"))
      val hostHtml: String = pageHtml(dir, host)
      val contentAt: Int = hostHtml.indexOf("""class="transclusion-content"""")
      assert(contentAt >= 0, hostHtml)
      val copied: String = hostHtml.substring(contentAt, hostHtml.indexOf("</aside>", contentAt))
      assert(copied.contains("ChildBody"), copied)
      assert(copied.contains(s"""href="${notesSib.publishedPath}""""), copied)
      assert(!copied.contains(otherSib.publishedPath.toString), copied)
      assert(!copied.contains("OtherSibBody"), copied)
  }

  test("./Foo.md stays unresolved when the only Foo.md is in another directory") {
    withSite(Seq(
      "index.md" -> "Home.\n",
      "notes/index.md" ->
        """[dot](./Foo.md)
          |
          |[bare](Foo.md)
          |""".stripMargin,
      "a/Foo.md" -> "A body.\n"
    )): (site, dir) =>
      val notesSource: String = source(dir, "notes/index.md")
      assert(notesSource.contains("./Foo.md"))
      assert(notesSource.contains("](Foo.md)"))
      val notes = sourcePage(site, Seq("notes", "index"))
      val other = sourcePage(site, Seq("a", "Foo"))
      val notesHtml: String = pageHtml(dir, notes)
      val dot: String = tagContaining(notesHtml, """href="./Foo.md"""")
      assert(dot.contains("unresolved-link"), dot)
      assert(!dot.contains(other.publishedPath.toString), dot)
      val body: String = pageBody(notesHtml)
      assert(body.contains(s"""href="${other.publishedPath}""""), body)
      val errors: String = html(dir, "errors.html")
      assert(errors.contains("""id="unresolved""""), errors)
      assert(errors.contains("./Foo.md"), errors)
  }

  test("a bare name in the linking folder beats a root file") {
    withSite(Seq(
      "index.md" -> "Home.\n",
      "Foo.md" -> "Root body.\n",
      "notes/index.md" -> "[bare](Foo.md)\n",
      "notes/Foo.md" -> "Notes body.\n"
    )): (site, dir) =>
      val notesSource: String = source(dir, "notes/index.md")
      assert(notesSource.contains("](Foo.md)"))
      assert(!notesSource.contains("./Foo.md"))
      val notes = sourcePage(site, Seq("notes", "index"))
      val notesFoo = sourcePage(site, Seq("notes", "Foo"))
      val rootFoo = sourcePage(site, Seq("Foo"))
      val body: String = pageBody(pageHtml(dir, notes))
      assert(body.contains(s"""href="${notesFoo.publishedPath}""""), body)
      assert(!body.contains(s"""href="${rootFoo.publishedPath}""""), body)
  }

  test("a shared bare name is the source path with the fewest segments") {
    withSite(Seq(
      "index.md" -> "Home.\n",
      "other/index.md" -> "[bare](Foo.md)\n",
      "b/c/Foo.md" -> "Deep body.\n",
      "a/Foo.md" -> "Short body.\n"
    )): (site, dir) =>
      val linkingSource: String = source(dir, "other/index.md")
      assert(linkingSource.contains("](Foo.md)"))
      assert(!linkingSource.contains("./Foo.md"))
      val linking = sourcePage(site, Seq("other", "index"))
      val short = sourcePage(site, Seq("a", "Foo"))
      val deep = sourcePage(site, Seq("b", "c", "Foo"))
      val body: String = pageBody(pageHtml(dir, linking))
      assert(body.contains(s"""href="${short.publishedPath}""""), body)
      assert(!body.contains(s"""href="${deep.publishedPath}""""), body)
  }

  test("a shared bare name with the same depth uses source path spelling") {
    withSite(Seq(
      "index.md" -> "Home.\n",
      "other/index.md" -> "[bare](Foo.md)\n",
      "notes/Foo.md" -> "Notes body.\n",
      "notes-extra/Foo.md" -> "Extra body.\n"
    )): (site, dir) =>
      val linkingSource: String = source(dir, "other/index.md")
      assert(linkingSource.contains("](Foo.md)"))
      assert(!linkingSource.contains("./Foo.md"))
      val linking = sourcePage(site, Seq("other", "index"))
      val notesFoo = sourcePage(site, Seq("notes", "Foo"))
      val extraFoo = sourcePage(site, Seq("notes-extra", "Foo"))
      val body: String = pageBody(pageHtml(dir, linking))
      assert(body.contains(s"""href="${extraFoo.publishedPath}""""), body)
      assert(!body.contains(s"""href="${notesFoo.publishedPath}""""), body)
  }

  test("inline-list prose resolves a markdown link from the absorbed file") {
    withSite(Seq(
      "index.md" -> "Home.\n",
      "sib.md" -> "RootDecoyBody\n",
      "name/lists.xml" ->
        """<entityLists>
          |  <title>Catalog</title>
          |  <listPerson n="jews"><title>Jews</title></listPerson>
          |</entityLists>
          |""".stripMargin,
      "name/lists/ada.xml" ->
        """<person>
          |  <persName>Ada</persName>
          |</person>
          |""".stripMargin,
      "name/lists/jews.md" ->
        """[Sib](./sib.md)
          |
          |[Knuth](./sib.md#knuth)
          |
          |![[sib.md]]
          |""".stripMargin,
      "name/lists/sib.md" ->
        """ListsSiblingBody
          |
          |<div class="bibliography-item" id="knuth">
          |<p>Knuth.</p>
          |</div>
          |""".stripMargin
    )): (site, dir) =>
      val jewsSource: String = source(dir, "name/lists/jews.md")
      assert(jewsSource.contains("./sib.md"))
      assert(jewsSource.contains("./sib.md#knuth"))
      assert(jewsSource.contains("![[sib.md]]"))
      assert(!jewsSource.contains("](sib.md)"))
      val sibSource: String = source(dir, "name/lists/sib.md")
      assert(sibSource.contains("ListsSiblingBody"))
      assert(sibSource.contains("""class="bibliography-item""""))
      assert(sibSource.contains("""id="knuth""""))
      val rootSource: String = source(dir, "sib.md")
      assert(rootSource.contains("RootDecoyBody"))
      assert(!rootSource.contains("bibliography-item"))
      assert(!rootSource.contains("glossary-item"))
      assert(!File(dir, "name/sib.md").isFile)

      val catalog: MarkupPage = site.pages.pages.collectFirst:
        case page: MarkupPage if page.inlineListProse.isDefined => page
      .getOrElse(fail("catalog did not absorb the list file"))
      assert(catalog.inlineListProse.get.sourcePath.path == Seq("name", "lists", "jews"))
      val listsSib = sourcePage(site, Seq("name", "lists", "sib"))
      val rootSib = sourcePage(site, Seq("sib"))
      assert(listsSib.content.exists(_.bibliographyDefinitions.contains("knuth")))
      assert(!rootSib.content.exists(_.bibliographyDefinitions.contains("knuth")))
      val catalogHtml: String = pageHtml(dir, catalog)
      assert(catalogHtml.contains("ListsSiblingBody"), catalogHtml)
      assert(!catalogHtml.contains("RootDecoyBody"), catalogHtml)
      assert(catalogHtml.contains(s"""href="${listsSib.publishedPath}""""), catalogHtml)
      assert(!catalogHtml.contains(s"""href="${rootSib.publishedPath}""""), catalogHtml)
      assert(catalogHtml.contains("""class="transclusion""""), catalogHtml)
      assert(site.backLinks.all.exists(link => link.from == catalog && link.to.page == listsSib))
      assert(!site.backLinks.all.exists(_.to.page == rootSib))
      assert(site.readerFeatures.citation)
      val hrefs: String = site.transclusions.all.map(_.href).mkString(", ")
      val edge = site.transclusions.all.find(_.href == "sib.md").getOrElse(fail(hrefs))
      assert(edge.fromPage == catalog)
      edge.target match
        case TransclusionEdge.Target.Ok(found, _) =>
          assert(found == listsSib)
        case other =>
          fail(other.toString)
  }
