package org.podval.tools.publish.site

import ch.qos.logback.classic.spi.ILoggingEvent
import ch.qos.logback.classic.{Logger as LogBackLogger}
import ch.qos.logback.core.read.ListAppender
import org.podval.tools.publish.util.{Files, Json, SiteOptions}
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.LoggerFactory
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}
import scala.jdk.CollectionConverters.*

final class StoreProseSpec extends AnyFunSuite:
  private val files: Map[String, String] = Map(
    "_site_config.yml" ->
      """title: Sidecar Isolated
        |description: sidecar checks
        |url: http://sidecar.test
        |author: Test
        |email: test@sidecar.test
        |lang: en
        |search:
        |  enabled: true
        |""".stripMargin,
    "_terms.xml" ->
      """<?xml version="1.0" encoding="UTF-8"?>
        |<Terms>
        |  <term id="archive" selector="yes">
        |    <name lang="en" n="archive" plural="archives"/>
        |  </term>
        |</Terms>
        |""".stripMargin,
    "index.md" -> "Home.\n",
    "other.md" ->
      """# Other
        |
        |Other body.
        |""".stripMargin,
    "linkstore/index.xml" ->
      """<store>
        |  <title>Link Catalog</title>
        |</store>
        |""".stripMargin,
    "linkstore/index.md" ->
      """# Link Heading
        |
        |See [[other]].
        |""".stripMargin,
    "addstore/index.xml" ->
      """<store>
        |  <title>Add Catalog</title>
        |</store>
        |""".stripMargin,
    "addstore/index.adoc" ->
      """= Add Heading
        |
        |[.add]#sidecar added words#
        |""".stripMargin,
    "shelf/index.xml" ->
      """<store>
        |  <name lang="en" n="shelf"/>
        |  <title>Catalog Shelf</title>
        |  <abstract><p>Shelf abstract line.</p></abstract>
        |</store>
        |""".stripMargin,
    "shelf/index.md" ->
      """# Shelf Prologue
        |
        |Shelf prose not in search.
        |""".stripMargin,
    "shelf/child.md" -> "Child of the shelf.\n",
    "col/index.xml" ->
      """<collection n="1">
        |  <title>Catalog Col</title>
        |  <abstract><p>Col abstract line.</p></abstract>
        |</collection>
        |""".stripMargin,
    "col/index.md" ->
      """# Col Prologue
        |
        |Col prose not in search.
        |""".stripMargin,
    "col/001.md" -> "A row.\n",
    "archive.xml" ->
      """<store>
        |  <name lang="en" n="archive"/>
        |  <title>Archive Catalog</title>
        |  <file>child.md</file>
        |</store>
        |""".stripMargin,
    "archive.md" ->
      """# Archive Prologue
        |
        |Archive prose paragraph.
        |""".stripMargin,
    "archive/child.md" ->
      """# Archive Child
        |
        |Archive child body.
        |""".stripMargin,
    "archive/stray.md" -> "Archive stray.\n",
    "plain/index.xml" ->
      """<store>
        |  <name lang="en" n="plain"/>
        |  <title>Plain Catalog</title>
        |</store>
        |""".stripMargin,
    "plain/index.md" -> "Plain paragraph only.\n",
    "docside.xml" -> "<article><para>DocBook para text.</para></article>\n",
    "docside.md" -> "DOCSIDE-MD\n",
    "claimed.md" -> "CLAIMED-BESIDE\n",
    "claimed/index.xml" ->
      """<store>
        |  <title>Claimed Catalog</title>
        |</store>
        |""".stripMargin,
    "assetnote.xml" ->
      """<store>
        |  <title>Asset Catalog</title>
        |</store>
        |""".stripMargin,
    "assetnote.md" ->
      """# Asset Prose
        |
        |Asset paragraph.
        |""".stripMargin,
    "assetnote.yml" -> "asset: true\n",
    "passdir/index.xml" ->
      """<store>
        |  <title>Pass Catalog</title>
        |</store>
        |""".stripMargin,
    "passdir/index.md" ->
      """# Pass Prose
        |
        |Pass paragraph.
        |""".stripMargin,
    "passdir/index.yml" -> "asset: true\n",
    "keptnote.xml" ->
      """<store>
        |  <title>Kept Catalog</title>
        |</store>
        |""".stripMargin,
    "keptnote.md" ->
      """---
        |title: Kept Heading
        |---
        |# Kept Heading
        |
        |Kept paragraph.
        |""".stripMargin,
    "keptnote.yml" -> "asset: true\n"
  )

  private def withSite(body: (Site, File) => Unit): Unit =
    withSiteFiles(files)(body)

  // `withSite` always writes the shared `files` map. This writes only `sources`.
  private def withSiteFiles(sources: Map[String, String])(body: (Site, File) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-store-prose")
    try
      val dir: File = path.toFile
      val written: Map[String, String] =
        if sources.contains("_site_config.yml") then sources
        else sources.updated(
          "_site_config.yml",
          """title: Sidecar Isolated
            |description: sidecar checks
            |url: http://sidecar.test
            |author: Test
            |email: test@sidecar.test
            |lang: en
            |""".stripMargin
        )
      written.foreach: (relative, content) =>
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

  private def read(target: File, relative: String): String =
    val file: File = File(target, relative)
    assert(file.isFile, s"missing $relative under $target")
    Files.read(file).replaceAll("\\s+", " ").replace("= ", "=")

  private def record(json: String, href: String): String =
    val needle: String = s""""href":${Json.string(href)}"""
    val start: Int = json.indexOf(needle)
    assert(start >= 0, s"missing $href in $json")
    val end: Int = json.indexOf('}', start)
    assert(end >= 0, json)
    json.substring(start, end + 1)

  test("sidecar prose replaces the heading, stays out of search, and is still harvested") {
    withSite: (_, target) =>
      val home: String = read(target, "index.html")
      assert(home.contains("""name="apparatus-add""""), home)
      val added: String = read(target, "addstore/index.html")
      assert(added.contains("sidecar added words"), added)
      assert(added.contains("""class="store-current">Add Heading</l>"""), added)
      val linked: String = read(target, "linkstore/index.html")
      assert(linked.contains("""href="/other.html""""), linked)
      val other: String = read(target, "other.html")
      assert(other.contains("""class="backlinks""""), other)
      assert(other.contains("""href="/linkstore/index.html"""), other)

      val json: String = read(target, "search.json")
      assert(!json.contains("/shelf/index.html"), json)
      assert(!json.contains("Shelf prose not in search"), json)
      assert(!json.contains("Col prose not in search"), json)
      assert(!json.contains("Col Prologue"), json)
      val col: String = record(json, "/col/index.html")
      assert(col.contains(""""kind":"collection""""), col)
      assert(col.contains(""""title":"Catalog Col""""), col)
      assert(col.contains("Col abstract line."), col)
      assert(!col.contains("Col Prologue"), col)

      val archive: String = read(target, "archive/index.html")
      assert(archive.contains("""class="store-current">Archive Prologue</l>"""), archive)
      assert(archive.contains("Archive prose paragraph."), archive)
      assert(archive.contains("Archive Child"), archive)
      assert(!archive.contains("Archive stray."), archive)
      val plain: String = read(target, "plain/index.html")
      val plainHeaderAt: Int = plain.indexOf("""class="store-header"""")
      val plainBodyAt: Int = plain.indexOf("""class="page-body"""")
      val plainHeader: String = plain.substring(plainHeaderAt, plainBodyAt)
      assert(plainHeader.contains("plain"), plainHeader)
      assert(plainHeader.contains("Plain Catalog"), plainHeader)
      assert(plain.contains("Plain paragraph only."), plain)
      assert(plain.contains("<title>Plain Catalog | Sidecar Isolated</title>"), plain)
      val doc: String = read(target, "docside.html")
      assert(doc.contains("DOCSIDE-MD"), doc)
      assert(!doc.contains("DocBook para text."), doc)
      assert(!doc.contains("""class="store-header""""), doc)
      val claimed: String = read(target, "claimed/index.html")
      assert(claimed.contains("Claimed Catalog"), claimed)
      assert(!claimed.contains("CLAIMED-BESIDE"), claimed)
      assert(!File(target, "claimed.html").isFile)

      val errors: String = read(target, "errors.html")
      assert(errors.contains("(/archive/stray.md)"), errors)
      assert(!errors.contains("(/archive.md)"), errors)
      assert(errors.contains("multiple markup files for docside"), errors)
      assert(errors.contains("/docside.md"), errors)
      assert(errors.contains("/docside.xml"), errors)
      assert(errors.contains("both claim this directory"), errors)
      assert(errors.contains("/claimed.md"), errors)
      assert(errors.contains("/claimed/index.xml"), errors)
      assert(
        errors.contains("multiple markup files for assetnote: /assetnote.md, /assetnote.xml"),
        errors
      )
      assert(!errors.contains("multiple prose sidecars for assetnote"), errors)
      assert(Files.read(File(target, "assetnote.md")) == files("assetnote.md"))
      assert(!File(target, "assetnote.html").isFile)
      assert(!File(target, "assetnote.xml").isFile)
      assert(
        errors.contains("multiple markup files for index: /passdir/index.md, /passdir/index.xml"),
        errors
      )
      assert(!errors.contains("multiple prose sidecars for index: /passdir/"), errors)
      val passCopy: String = Files.read(File(target, "passdir/index.html"))
      assert(passCopy == files("passdir/index.md"), passCopy)
      assert(!passCopy.contains("store-header"), passCopy)
      assert(!passCopy.contains("Pass Catalog"), passCopy)
      val kept: String = read(target, "keptnote.html")
      assert(kept.contains("""class="store-current">Kept Heading</l>"""), kept)
      assert(kept.contains("Kept paragraph."), kept)
      assert(kept.contains("""class="store-header""""), kept)
      assert(!File(target, "keptnote.md").isFile)
      assert(!File(target, "keptnote.xml").isFile)
      assert(!errors.contains("multiple markup files for keptnote"), errors)
      assert(!errors.contains("multiple prose sidecars for keptnote"), errors)
  }

  test("store prose resolves a relative asset from the published page") {
    val svg: String = """<svg xmlns="http://www.w3.org/2000/svg" width="1" height="1"/>"""
    withSiteFiles(Map(
      "index.md" -> "Home.\n",
      "archive.xml" ->
        """<store>
          |  <title>Archive Catalog</title>
          |</store>
          |""".stripMargin,
      "archive.md" ->
        """![scan](scan.svg)
          |
          |![beside](only-beside.svg)
          |""".stripMargin,
      "archive/scan.svg" -> svg,
      "only-beside.svg" -> svg,
      "plain/index.xml" ->
        """<store>
          |  <title>Plain Catalog</title>
          |</store>
          |""".stripMargin,
      "plain/index.md" -> "![inner](inner.svg)\n",
      "plain/inner.svg" -> svg
    )): (_, target) =>
      val archive: String = read(target, "archive/index.html")
      assert(archive.contains("""src="/archive/scan.svg""""), archive)
      assert(!archive.contains("""src="/only-beside.svg""""), archive)
      val errors: String = read(target, "errors.html")
      assert(errors.contains("missing asset"), errors)
      assert(errors.contains("only-beside.svg"), errors)
      val plain: String = read(target, "plain/index.html")
      assert(plain.contains("""src="/plain/inner.svg""""), plain)
  }

  test("broken sidecar front matter fails the build") {
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-store-prose-broken")
    val appender: ListAppender[ILoggingEvent] = new ListAppender[ILoggingEvent]
    var attached: Option[LogBackLogger] = None
    try
      val dir: File = path.toFile
      Map(
        "_site_config.yml" ->
          """title: Broken Sidecar
            |description: sidecar failure
            |url: http://broken.test
            |author: Test
            |email: test@broken.test
            |lang: en
            |""".stripMargin,
        "index.md" -> "Home.\n",
        "shelf/index.xml" ->
          """<store>
            |  <title>Ok</title>
            |</store>
            |""".stripMargin,
        "shelf/index.md" ->
          """---
            |title: [
            |---
            |# Heading
            |""".stripMargin
      ).foreach: (relative, content) =>
        Files.write(File(dir, relative), content)
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(File(dir, "_site").getAbsolutePath)
      ))
      val logger: LogBackLogger = LoggerFactory.getLogger(classOf[Site]).asInstanceOf[LogBackLogger]
      appender.start()
      logger.addAppender(appender)
      attached = Some(logger)
      val thrown: IllegalStateException = intercept[IllegalStateException]:
        site.generate()
      assert(thrown.getMessage.contains("There were errors"), thrown.getMessage)
      val logged: String = appender.list.asScala.map(_.getMessage).mkString("\n")
      assert(logged.contains("malformed frontmatter"), logged)
      assert(logged.contains("/shelf/index.md"), logged)
    finally
      attached.foreach(_.detachAppender(appender))
      appender.stop()
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
  }
