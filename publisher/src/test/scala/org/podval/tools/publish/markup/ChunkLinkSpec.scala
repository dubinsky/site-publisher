package org.podval.tools.publish.markup

import org.podval.tools.publish.page.{MarkupPage, PageSource}
import org.podval.tools.publish.site.{Site, SiteOptions}
import org.podval.tools.publish.util.Files
import org.podval.xml.{HtmlXmlWriterConfig, Xml}
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class ChunkLinkSpec extends AnyFunSuite:
  private def withSite(body: (Site, File) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-chunk-links")
    try
      val dir: File = path.toFile
      val files: Map[String, String] = Map(
        "_site_config.yml" ->
          """title: Chunk Link Fixture
            |description: section chunk hrefs
            |domain: chunk.test
            |author: Test
            |email: test@chunk.test
            |""".stripMargin,
        "index.md" -> "Home.\n",
        "book.md" ->
          """---
            |title: Book
            |chunk: true
            |chunk-depth: 2
            |---
            |[See the alpha section](#Alpha)
            |
            |[See the nested section](#Alpha-One)
            |
            |## Alpha
            |
            |Alpha body.
            |
            |### Alpha One
            |
            |Nested leaf.
            |
            |## Index
            |
            |Index body.
            |""".stripMargin,
        "other.xml" ->
          """<entityLists>
            |  <title>Other</title>
            |  <listPlace n="cities"><title>Cities</title></listPlace>
            |</entityLists>
            |""".stripMargin,
        "other/cities.md" -> "[Kept fragment](#not-authored)\n",
        "other/Rome.xml" ->
          """<place>
            |  <placeName>Rome</placeName>
            |</place>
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

  private def anchorHref(page: String, text: String): String =
    val at: Int = page.indexOf(text)
    assert(at >= 0, s"missing link text '$text'")
    val start: Int = page.lastIndexOf("<a ", at)
    assert(start >= 0, page)
    val end: Int = page.indexOf('>', start)
    assert(end > start, page)
    val tag: String = page.substring(start, end + 1)
    val key: String = "href=\""
    val hrefAt: Int = tag.indexOf(key)
    assert(hrefAt >= 0, tag)
    val hrefStart: Int = hrefAt + key.length
    val hrefEnd: Int = tag.indexOf('"', hrefStart)
    assert(hrefEnd > hrefStart, tag)
    tag.substring(hrefStart, hrefEnd)

  test("#Alpha and #Alpha-One point at their own chunk files") {
    withSite: (_, target) =>
      assert(File(target, "book/Alpha.html").isFile)
      assert(File(target, "book/Alpha-One.html").isFile)
      val tocFile: File = File(target, "book/index.html")
      assert(tocFile.isFile, tocFile.getPath)
      val toc: String = Files.read(tocFile).replaceAll("\\s+", " ").replace("= ", "=")
      assert(anchorHref(toc, "See the alpha section") == "Alpha.html#Alpha", toc)
      assert(anchorHref(toc, "See the nested section") == "Alpha-One.html#Alpha-One", toc)
      assert(File(target, "book/Index-2.html").isFile, Option(File(target, "book").list()).map(_.mkString(", ")).getOrElse(""))
      val tocPage: String = Files.read(tocFile).replaceAll("\\s+", " ")
      assert(tocPage.contains("See the alpha section") || tocPage.contains("Alpha"), tocPage)
      assert(!Files.read(tocFile).contains("Index body."), tocFile.getPath)
  }

  test("keepUnauthoredFragment intrapage link uses the root chunk") {
    withSite: (site, _) =>
      val found: Option[MarkupPage] = site.pages.pages.collectFirst:
        case page: MarkupPage if page.inlineListProse.isDefined && page.keepUnauthoredFragment => page
      assert(found.isDefined, site.pages.pages.map(_.path.toString).mkString(", "))
      val catalog: MarkupPage = found.get
      assert(catalog.asFullMarkupPage.isDefined, catalog.getClass.getName)
      val prose: PageSource = catalog.inlineListProse.get
      assert(prose.page eq catalog, prose.page.path.toString)
      // The written catalog renders this prose as terminal, which skips sectionOf.
      val body: Option[Xml.Element] = prose.content.markupContent(sectionId = None, isTerminal = false)
      assert(body.isDefined, "non-terminal prose render")
      val html: String = HtmlXmlWriterConfig.render(body.get).replaceAll("\\s+", " ")
      assert(anchorHref(html, "Kept fragment") == "index.html#not-authored", html)
  }
