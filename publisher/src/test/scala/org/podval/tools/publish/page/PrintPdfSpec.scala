package org.podval.tools.publish.page

import org.apache.pdfbox.Loader
import org.apache.pdfbox.text.PDFTextStripper
import org.podval.tools.publish.site.{Site, SiteOptions}
import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class PrintPdfSpec extends AnyFunSuite:
  private val siteConfig: String =
    """title: Print Fixture
      |description: print and PDF fixture
      |domain: print.test
      |author: Test
      |email: test@print.test
      |lang: en
      |""".stripMargin

  private def withSite(files: Map[String, String])(body: File => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-print-pdf")
    try
      val dir: File = path.toFile
      (files + ("_site_config.yml" -> siteConfig)).foreach: (relative, content) =>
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

  private def html(target: File, relative: String): String =
    Files.read(File(target, relative))

  private def pdfText(target: File, relative: String): String =
    val pdf: File = File(target, relative)
    assert(pdf.isFile, s"missing $relative")
    val document = Loader.loadPDF(pdf)
    try PDFTextStripper().getText(document).replaceAll("\\s+", " ")
    finally document.close()

  test("PDF opens a folded admonition and fills TOC numbers without printing 0") {
    withSite(Map(
      "index.md" ->
        """---
          |title: Home
          |---
          |Home.
          |""".stripMargin,
      "notes.md" ->
        """---
          |title: Notes
          |pdf: true
          |toc-depth: 2
          |---
          |## Alpha
          |
          |Visible alpha body.
          |
          |> [!faq]- Folded
          |> Secret folded body.
          |
          |## Beta
          |
          |Visible beta body.
          |
          |<ul class="toc">
          |<li class="toc-section"><a href="#missing-section">Missing</a></li>
          |<li class="toc-section"><a href="#%E0%A4%A">Broken</a></li>
          |</ul>
          |""".stripMargin
    )): target =>
      val page: String = html(target, "notes.html")
      assert(page.contains("expandPrintDetails"), page)
      assert(page.contains("""details class="admonition""""), page)
      assert(page.contains("Secret folded body"), page)
      val text: String = pdfText(target, "notes.pdf")
      assert(text.contains("Secret folded body"), text)
      assert(text.contains("Visible alpha body"), text)
      assert(!text.contains("Missing 0"), text)
      assert(!text.contains("Broken 0"), text)
  }

  test("verse line numbers stay on l@n and l@lineno") {
    withSite(Map(
      "index.md" ->
        """---
          |title: Home
          |---
          |Home.
          |""".stripMargin,
      "verse.xml" ->
        """<TEI>
          |  <teiHeader><fileDesc><titleStmt><title>Verse</title></titleStmt></fileDesc></teiHeader>
          |  <text xml:lang="he"><body>
          |    <p>
          |      <l n="1">שורה ראשונה</l>
          |      <l lineno="2">second line</l>
          |    </p>
          |  </body></text>
          |</TEI>
          |""".stripMargin
    )): target =>
      val page: String = html(target, "verse.html")
      assert(page.contains("""<l n="1">"""), page)
      assert(page.contains("""<l lineno="2">"""), page)
      val css: String = html(target, "assets/css/tei.css")
      assert(css.contains("l[n]:not([lineno]):before"), css)
      assert(css.contains("content: attr(n)"), css)
  }
