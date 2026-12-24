package org.podval.tools.publish.site

import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class GraphSpec extends AnyFunSuite:
  private def tei(body: String): String =
    s"""<TEI>
       |  <teiHeader><fileDesc><titleStmt><title>000</title></titleStmt></fileDesc></teiHeader>
       |  <text><body><p>$body</p></body></text>
       |</TEI>
       |""".stripMargin

  private def withSite(files: Map[String, String])(body: (Site, File) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-graph")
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

  private def config(
    extra: String = "graph:\n  enabled: true\n"
  ): String =
    s"""title: Graph Fixture
       |description: graph tests
       |domain: graph.test
       |author: Test
       |email: test@graph.test
       |$extra""".stripMargin

  private def notes: Map[String, String] = Map(
    "index.md" -> "See [[a]].\n",
    "a.md" ->
      """---
        |title: A
        |---
        |![[b]]
        |""".stripMargin,
    "b.md" ->
      """---
        |title: B
        |---
        |Isolated.
        |""".stripMargin
  )

  private def assertGraphForms(
    page: String,
    plural: String,
    forms: Seq[(String, String)],
    absent: Seq[String]
  ): Unit =
    assert(page.contains("""id="site-graph-status""""), page)
    assert(page.contains("""data-status="{n} {nodes}, {e} {edges}""""), page)
    assert(page.contains("""{n}"""), page)
    assert(page.contains("""{e}"""), page)
    assert(page.contains("""{nodes}"""), page)
    assert(page.contains("""{edges}"""), page)
    assert(page.contains(s"""data-plural="$plural""""), page)
    forms.foreach: (name, value) =>
      assert(page.contains(s"""$name="$value""""), page)
    absent.foreach: name =>
      assert(!page.contains(name), page)

  private def html(target: File, relative: String): String =
    val file: File = File(target, relative)
    assert(file.isFile, s"missing $relative under $target")
    Files.read(file)

  private def json(target: File): String =
    val file: File = File(target, "graph.json")
    assert(file.isFile, s"missing graph.json under $target")
    Files.read(file)

  private def node(graph: String, id: String): String =
    val marker: String = s""""id":"$id""""
    val idAt: Int = graph.indexOf(marker)
    assert(idAt >= 0, s"missing $id in $graph")
    graph.substring(graph.lastIndexOf("{", idAt), graph.indexOf("}", idAt) + 1)

  test("emits graph.json and graph.html when enabled") {
    withSite(notes + ("_site_config.yml" -> config())): (_, target) =>
      val graph: String = json(target)
      assert(graph.contains(""""id":"/index.html""""), graph)
      assert(graph.contains(""""id":"/a.html""""), graph)
      assert(graph.contains(""""id":"/b.html""""), graph)
      assert(node(graph, "/index.html").contains(""""kind":"directory""""), graph)
      assert(node(graph, "/a.html").contains(""""kind":"page""""), graph)
      assert(node(graph, "/b.html").contains(""""kind":"page""""), graph)
      assert(graph.contains(""""source":"/index.html","target":"/a.html","kind":"link""""), graph)
      assert(graph.contains(""""source":"/a.html","target":"/b.html","kind":"transclude""""), graph)
      assert(!graph.contains("/errors.html"), graph)
      val page: String = html(target, "graph.html")
      assert(page.contains("""id="site-graph""""), page)
      assert(page.contains("cdnjs.cloudflare.com/ajax/libs/cytoscape/3.34.2/cytoscape.esm.min.mjs"), page)
      assert(page.contains("""href="/assets/css/graph.css""""), page)
      assert(page.contains("/assets/js/graph.js"), page)
      assert(page.contains("\nimport { run } from \"/assets/js/graph.js\";"), page)
      assert(page.contains("\nrun(cytoscape);"), page)
      assert(!page.contains("&lt;"), page)
      assert(!page.contains("&amp;&amp;"), page)
      assert(!page.contains("cdnjs.cloudflare.com/ajax/libs/cytoscape/3.34.2/assets/css/graph.css"), page)
      assert(File(target, "assets/css/graph.css").isFile)
      assert(File(target, "assets/js/graph.js").isFile)
      val script: String = html(target, "assets/js/graph.js")
      assert(script.contains("fromTyping"), script)
      assert(script.contains("isContentEditable"), script)
      assert(script.contains("e.altKey || e.ctrlKey || e.metaKey || e.shiftKey"), script)
      assertGraphForms(page, "en", Seq(
        "data-node-one" -> "node",
        "data-node-other" -> "nodes",
        "data-edge-one" -> "edge",
        "data-edge-other" -> "edges"
      ), Seq(
        "data-node-two", "data-edge-two",
        "data-node-few", "data-edge-few",
        "data-node-many", "data-edge-many"
      ))
  }

  test("graph status carries Russian cardinal forms and not two") {
    withSite(notes + ("_site_config.yml" -> config(
      """lang: ru
        |graph:
        |  enabled: true
        |""".stripMargin
    ))): (_, target) =>
      val page: String = html(target, "graph.html")
      assertGraphForms(page, "ru", Seq(
        "data-node-one" -> "узел",
        "data-node-few" -> "узла",
        "data-node-many" -> "узлов",
        "data-edge-one" -> "ребро",
        "data-edge-few" -> "ребра",
        "data-edge-many" -> "рёбер"
      ), Seq(
        "data-node-two", "data-edge-two",
        "data-node-other", "data-edge-other"
      ))
  }

  test("include-transclusions false omits transclude edges") {
    withSite(notes + ("_site_config.yml" -> config(
      """graph:
        |  enabled: true
        |  include-transclusions: false
        |""".stripMargin
    ))): (_, target) =>
      val graph: String = json(target)
      assert(graph.contains(""""source":"/index.html","target":"/a.html","kind":"link""""), graph)
      assert(!graph.contains(""""kind":"transclude""""), graph)
  }

  test("omitted graph writes neither file") {
    withSite(notes + ("_site_config.yml" -> config(extra = ""))): (_, target) =>
      assert(!File(target, "graph.json").exists)
      assert(!File(target, "graph.html").exists)
  }

  test("exclude-path-prefixes days matches source path after Posts.path remap") {
    val dailyFiles: Map[String, String] = Map(
      ".obsidian/daily-notes.json" -> """{"folder":"days"}""",
      "index.md" -> "Home.\n",
      "days/2020-10-23.md" -> "Daily.\n"
    )
    withSite(dailyFiles + ("_site_config.yml" -> config(
      """graph:
        |  enabled: true
        |  exclude-path-prefixes:
        |    - days
        |""".stripMargin
    ))): (_, target) =>
      val graph: String = json(target)
      assert(!graph.contains("/2020/10/23/index.html"), graph)
      assert(graph.contains(""""id":"/index.html""""), graph)
    withSite(dailyFiles + ("_site_config.yml" -> config())): (_, target) =>
      val graph: String = json(target)
      assert(graph.contains(""""id":"/2020/10/23/index.html""""), graph)
      assert(node(graph, "/2020/10/23/index.html").contains(""""kind":"post""""), graph)
      assert(graph.contains(""""group":"days""""), graph)
  }

  test("exclude-path-prefixes archive matches source path not collection alias") {
    val archiveFiles: Map[String, String] = Map(
      "index.md" -> "Home.\n",
      "archive/col.xml" ->
        """<collection n="1" alias="col">
          |  <title>Case</title>
          |</collection>
          |""".stripMargin,
      "archive/col/000.xml" -> tei("Body.")
    )
    withSite(archiveFiles + ("_site_config.yml" -> config(
      """graph:
        |  enabled: true
        |  exclude-path-prefixes:
        |    - archive
        |""".stripMargin
    ))): (_, target) =>
      val graph: String = json(target)
      assert(!graph.contains("/archive/col/000.html"), graph)
      assert(graph.contains(""""id":"/index.html""""), graph)
    withSite(archiveFiles + ("_site_config.yml" -> config())): (_, target) =>
      val graph: String = json(target)
      assert(graph.contains(""""id":"/archive/col/000.html""""), graph)
      assert(node(graph, "/archive/col/000.html").contains(""""kind":"tei""""), graph)
      assert(node(graph, "/archive/col/index.html").contains(""""kind":"store""""), graph)
  }

  test("named-windows emits node target") {
    withSite(notes + ("_site_config.yml" -> config(
      """named-windows: true
        |graph:
        |  enabled: true
        |""".stripMargin
    ))): (_, target) =>
      val graph: String = json(target)
      assert(graph.contains(""""target":"hierarchyViewer""""), graph)
  }

  test("a year page is not a node and its prose link is not an edge") {
    withSite(Map(
      "_site_config.yml" -> config(),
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
      "archive/case/doc.xml" -> tei("Doc."),
      "note.md" ->
        """---
          |title: Note
          |---
          |Note.
          |""".stripMargin,
      "archive-years.md" -> "See [Note](/note.html).\n"
    )): (_, target) =>
      val graph: String = json(target)
      assert(graph.contains(""""id":"/note.html""""), graph)
      assert(node(graph, "/note.html").contains(""""kind":"page""""), graph)
      assert(node(graph, "/archive/index.html").contains(""""kind":"store""""), graph)
      assert(node(graph, "/archive/case/index.html").contains(""""kind":"store""""), graph)
      assert(node(graph, "/archive/case/doc.html").contains(""""kind":"tei""""), graph)
      assert(!graph.contains("/archive-years"), graph)
      assert(!graph.contains(""""source":"/archive-years.html""""), graph)
  }

  test("a one-list prose link and inline category are edges and the inline tag is not on the node") {
    withSite(Map(
      "_site_config.yml" -> config(),
      "other.xml" ->
        """---
          |categories:
          |  - "[[Shared]]"
          |---
          |<entityLists>
          |  <title>Other</title>
          |  <listPlace n="cities"><title>Cities</title></listPlace>
          |</entityLists>
          |""".stripMargin,
      "other/rome.xml" ->
        """<place>
          |  <placeName>Rome</placeName>
          |</place>
          |""".stripMargin,
      "other/cities.md" ->
        """---
          |categories:
          |  - "[[Shared]]"
          |  - "[[InlineOnly]]"
          |tags:
          |  - inline-tag
          |---
          |[Rome](rome.html)
          |""".stripMargin,
      "Shared.md" -> "Shared.\n",
      "InlineOnly.md" -> "Inline.\n"
    )): (_, target) =>
      val graph: String = json(target)
      assert(graph.contains(""""source":"/other/index.html","target":"/other/rome.html","kind":"link""""), graph)
      assert(graph.contains(""""source":"/other/index.html","target":"/Shared.html","kind":"link""""), graph)
      assert(graph.contains(""""source":"/other/index.html","target":"/InlineOnly.html","kind":"link""""), graph)
      val catalog: String = node(graph, "/other/index.html")
      assert(catalog.contains(""""kind":"entity-lists""""), catalog)
      assert(!catalog.contains("inline-tag"), catalog)
      assert(node(graph, "/other/rome.html").contains(""""kind":"entity""""), graph)
  }
