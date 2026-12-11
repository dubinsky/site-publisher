package org.podval.tools.publish.site

import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

/** Generate-time `query` and `tasks` fences. Not a real site. */
final class QueryBlockSpec extends AnyFunSuite:
  private def withSite(body: File => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-query")
    try
      val dir: File = path.toFile
      files.foreach: (relative, content) =>
        Files.write(File(dir, relative), content)
      val target: File = File(dir, "_site")
      Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(target.getAbsolutePath),
        treatErrorsAsWarnings = true,
        logLevel = Level.WARN
      )).generate()
      body(target)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))

  private val files: Map[String, String] = Map(
    "_site_config.yml" ->
      """title: Query Fixture
        |description: query fences
        |domain: query.test
        |author: Test
        |email: test@query.test
        |lang: en
        |search:
        |  enabled: true
        |  exclude-path-prefixes:
        |    - secret
        |""".stripMargin,
    "_terms.xml" ->
      """<?xml version="1.0" encoding="UTF-8"?>
        |<Terms>
        |  <term id="archive" selector="yes">
        |    <name lang="en" n="archive" plural="archives"/>
        |  </term>
        |</Terms>
        |""".stripMargin,
    "index.md" ->
      """---
        |title: Home
        |---
        |Home.
        |""".stripMargin,
    "alpha.md" ->
      """---
        |title: Alpha
        |tags: [work]
        |---
        |- [ ] call the office ⏫
        |- [x] file the form
        |""".stripMargin,
    "beta.md" ->
      """---
        |title: Beta
        |tags: [home]
        |---
        |- [ ] paint 📅 2026-12-01
        |- [ ] later 📅 2026-12-20 🔺
        |""".stripMargin,
    "decoy.md" ->
      """---
        |title: Decoy
        |---
        |Please call later.
        |
        |- [x] call the office
        |""".stripMargin,
    "secret.md" ->
      """---
        |title: Hidden
        |---
        |- [ ] hidden chore
        |""".stripMargin,
    "list.md" ->
      """---
        |title: List
        |---
        |```query
        |tag:#work
        |```
        |
        |```query
        |task-todo:call
        |```
        |
        |```query
        |file:alpha.md
        |```
        |
        |```query
        |tag:missing
        |```
        |
        |```tasks
        |not done
        |sort by due
        |sort by priority
        |```
        |""".stripMargin,
    "bad.md" ->
      """---
        |title: Bad
        |---
        |```tasks
        |group by filename
        |```
        |""".stripMargin
  )

  private def read(target: File, relative: String): String =
    val file: File = File(target, relative)
    assert(file.isFile, s"missing $relative under $target")
    Files.read(file)

  private def elements(html: String, open: String, close: String): Seq[String] =
    val found: Iterator[String] = Iterator.unfold(html): rest =>
      val start: Int = rest.indexOf(open)
      if start < 0 then None
      else
        val from: Int = start + open.length
        val end: Int = rest.indexOf(close, from)
        assert(end >= 0, rest)
        Some((rest.substring(from, end), rest.substring(end + close.length)))
    found.toSeq

  test("query fences list matching pages and a tasks fence lists open checkboxes") {
    withSite: target =>
      val list: String = read(target, "list.html")
      val queries: Seq[String] = elements(list, """<ul class="query-results">""", "</ul>")
      assert(queries.size == 3, list)
      assert(queries.forall(_.contains(">Alpha<")), list)
      assert(queries.forall(!_.contains(">Beta<")), list)
      assert(queries.forall(!_.contains(">Decoy<")), list)
      assert(queries.forall(!_.contains(">Hidden<")), list)
      val empty: Seq[String] = elements(list, """<p class="query-empty">""", "</p>")
      assert(empty == Seq("No matches."), list)
      assert(!list.contains("language-query"), list)
      assert(!list.contains("language-tasks"), list)
      assert(!list.contains("tag:#work"), list)
      assert(!list.contains("file the form"), list)

      val tasks: Seq[String] = elements(list, """<ul class="task-list task-query">""", "</ul>")
      assert(tasks.size == 1, list)
      val taskList: String = tasks.head
      val paint: Int = taskList.indexOf("paint")
      val later: Int = taskList.indexOf("later")
      val call: Int = taskList.indexOf("call the office")
      val hidden: Int = taskList.indexOf("hidden chore")
      assert(paint >= 0 && later > paint && call > later && hidden > call, taskList)
      assert(taskList.contains("""href="/beta.html""""), taskList)
      assert(taskList.contains("""href="/alpha.html""""), taskList)
      assert(taskList.contains("""href="/secret.html""""), taskList)
      assert(taskList.contains("disabled"), taskList)
      assert(!taskList.contains("&nbsp;"), taskList)

      val bad: String = read(target, "bad.html")
      assert(bad.contains("language-tasks"), bad)
      assert(bad.contains("group by filename"), bad)
      val errors: String = read(target, "errors.html")
      assert(errors.contains("unknown tasks instruction 'group by filename'"), errors)

      val json: String = read(target, "search.json")
      assert(json.startsWith("""{"version":2,"records":["""), json)
      assert(json.contains(""""tags":["work"]"""), json)
      assert(json.contains("call the office"), json)
      assert(json.contains("\"text\":\"call the office"), json)
      assert(json.contains("\"text\":\"paint"), json)
      assert(json.contains(""""file":"alpha.md""""), json)
      assert(!json.contains("hidden chore"), json)
      assert(!json.contains("/secret.html"), json)
  }
