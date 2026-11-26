package org.podval.tools.publish.site

import org.podval.tools.publish.page.StoreTree
import org.podval.tools.publish.util.{Files, SiteOptions}
import org.scalatest.funsuite.AnyFunSuite
import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class CollectionAliasesSpec extends AnyFunSuite:
  private def tei(title: String, lang: String, extra: String = ""): String =
    s"""<TEI>
       |  <teiHeader><fileDesc><titleStmt><title>$title</title></titleStmt></fileDesc></teiHeader>
       |  <text xml:lang="$lang"><body>$extra<p>Body of $title.</p></body></text>
       |</TEI>
       |""".stripMargin

  private def withSite(body: (Site, File) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-aliases")
    try
      val dir: File = path.toFile
      Files.write(
        File(dir, "_site_config.yml"),
        """title: Alias Fixture
          |description: collection alias Worker table
          |url: http://alias.test
          |author: Test
          |email: test@alias.test
          |lang: ru
          |facsimiles-url: https://facsimiles.test/
          |""".stripMargin
      )
      Files.write(File(dir, "index.md"), "Home.\n")
      Files.write(
        File(dir, "archive/lvia/1799/2.xml"),
        """<collection n="2" alias="lvia1799-2">
          |  <title>Two</title>
          |</collection>
          |""".stripMargin
      )
      Files.write(
        File(dir, "archive/lvia/1799/2-2.xml"),
        """<collection n="2-2" alias="lvia1799-2-2">
          |  <title>Two-two</title>
          |</collection>
          |""".stripMargin
      )
      Files.write(
        File(dir, "col.xml"),
        """<collection n="1" alias="col">
          |  <title>Case</title>
          |</collection>
          |""".stripMargin
      )
      Files.write(
        File(dir, "col/000.xml"),
        tei("000", "ru", """<pb n="000-1"/>""")
      )
      Files.write(
        File(dir, "col/001.xml"),
        tei("001", "he", """<pb n="001-1"/>""")
      )
      Files.write(
        File(dir, "col/001-ru.xml"),
        tei("001-ru", "ru", """<pb n="001-1"/>""")
      )
      Files.write(
        File(dir, "col/255.2.xml"),
        tei("255.2", "ru")
      )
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

  private def rewritten(site: Site, href: String): Option[String] =
    site.pages.rewriteRequest(Path.fromHref(href)).map(_.toString)

  private def tableRewrite(table: Seq[CollectionAliases.Entry], href: String): Option[String] =
    CollectionAliases.rewrite(Path.fromHref(href), table).map(_.toString)

  private def htmlFiles(dir: File): Seq[File] =
    val listed: Seq[File] = Option(dir.listFiles()).toSeq.flatten
    listed.filter(file => file.isFile && file.getName.endsWith(".html")) ++
      listed.filter(_.isDirectory).flatMap(htmlFiles)

  private def rewriteJs: File =
    val candidates: Seq[File] = Seq(
      File("src/main/resources/org/podval/tools/publish/site/cloudflare/rewrite.js"),
      File("publisher/src/main/resources/org/podval/tools/publish/site/cloudflare/rewrite.js")
    )
    candidates.find(_.isFile).getOrElse(
      throw IllegalStateException(s"rewrite.js not found from ${new File(".").getAbsolutePath}")
    )

  private def redirectTarget(aliases: File, pathname: String): String =
    val script: String =
      """import { readFileSync } from "node:fs";
        |import { redirectTarget } from "./rewrite.js";
        |const aliases = JSON.parse(readFileSync(process.env.ALIASES, "utf8"));
        |const out = redirectTarget(process.env.PATHNAME, aliases);
        |process.stdout.write(out == null ? "" : String(out));
        |""".stripMargin
    val builder: ProcessBuilder = new ProcessBuilder("node", "--input-type=module", "-e", script)
      .directory(rewriteJs.getParentFile)
      .redirectErrorStream(true)
    val env: java.util.Map[String, String] = builder.environment()
    env.put("ALIASES", aliases.getAbsolutePath)
    env.put("PATHNAME", pathname)
    val process: Process = builder.start()
    val output: String = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    val code: Int = process.waitFor()
    assert(code == 0, output)
    output

  test("writes collection-aliases.json from store aliases") {
    withSite: (site, target) =>
      val json: String = Files.read(File(target, CollectionAliases.fileName))
      assert(json.contains("""["col"]"""), json)
      assert(json.contains("lvia1799-2-2"), json)
      val table: Seq[CollectionAliases.Entry] = CollectionAliases.entries(site.pages)
      assert(table.exists(_.from == Seq("col")))
      assert(table.exists(_.from == Seq("lvia1799-2-2")))
      val col: CollectionAliases.Entry = table.find(_.from == Seq("col")).get
      assert(col.to == Seq("col"))
      val siteStore = site.pages.siteStore
      assert(siteStore.names.hasName("Alias Fixture"))
      assert(StoreTree.pageAt(siteStore, "/col").isDefined)
      assert(StoreTree.pageAt(siteStore, "/lvia1799-2").isDefined)
  }

  test("table rewrite matches Pages.rewriteRequest") {
    withSite: (site, _) =>
      val table: Seq[CollectionAliases.Entry] = CollectionAliases.entries(site.pages)
      val hrefs: Seq[String] = Seq(
        "/col",
        "/col.html",
        "/col/000",
        "/col/000.html",
        "/col/255.2",
        "/col/facsimile/000",
        "/col/facsimile/000.html",
        "/col/000/facsimile",
        "/col/facsimile/001-ru",
        "/lvia1799-2",
        "/lvia1799-2-2"
      )
      hrefs.foreach: href =>
        val viaFind: Option[String] = rewritten(site, href)
        val viaTable: Option[String] = tableRewrite(table, href)
        assert(viaFind.nonEmpty, href)
        assert(viaTable == viaFind, s"$href: table=$viaTable find=$viaFind")
      assert(tableRewrite(table, "/col/001.xml").contains("/col/001.xml"))
  }

  test("slash-delimited longest prefix") {
    withSite: (site, _) =>
      val table: Seq[CollectionAliases.Entry] = CollectionAliases.entries(site.pages)
      assert(tableRewrite(table, "/lvia1799-2-2").contains("/archive/lvia/1799/2-2.html"))
      assert(tableRewrite(table, "/lvia1799-2").contains("/archive/lvia/1799/2.html"))
      assert(tableRewrite(table, "/css/style.css").isEmpty)
      assert(tableRewrite(table, "/graph.json").isEmpty)
  }

  test("sitemap and canonical use the written path") {
    withSite: (_, target) =>
      val written: String = "http://alias.test/archive/lvia/1799/2-2.html"
      val sitemap: String = Files.read(File(target, "sitemap.xml"))
      assert(sitemap.contains(written), sitemap)
      assert(!sitemap.contains("lvia1799-2-2"), sitemap)
      val page: String = Files.read(File(target, "archive/lvia/1799/2-2.html"))
        .replaceAll("\\s+", " ")
        .replace("= ", "=")
      assert(page.contains(s"""rel="canonical" href="$written""""), page)
      val shortHref: String = """href="/lvia1799-2-2.html""""
      val absoluteShort: String = """href="http://alias.test/lvia1799-2-2.html""""
      val offenders: Seq[String] = htmlFiles(target).filter { file =>
        val text: String = Files.read(file)
        text.contains(shortHref) || text.contains(absoluteShort)
      }.map(_.getPath)
      assert(offenders.isEmpty, offenders.mkString(", "))
  }

  test("redirectTarget is the long path only when it differs") {
    withSite: (_, target) =>
      val aliases: File = File(target, CollectionAliases.fileName)
      val long: String = redirectTarget(aliases, "/lvia1799-2")
      assert(long == "/archive/lvia/1799/2.html")
      assert(redirectTarget(aliases, long) == "")
      assert(redirectTarget(aliases, "/col/000.html") == "")
  }
