package org.podval.tools.publish.site

import org.podval.tools.publish.util.{Files, SiteOptions}
import org.podval.xml.HtmlXmlWriterConfig
import org.scalatest.funsuite.AnyFunSuite
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class FooterSpec extends AnyFunSuite:
  private val siteConfig: String =
    """title: Footer Fixture
      |description: aligned description
      |url: http://footer.test
      |author: Ada Lovelace
      |email: ada@footer.test
      |""".stripMargin

  private def withSite(extra: String)(check: Site => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-footer")
    try
      val dir: File = path.toFile
      Files.write(File(dir, "_site_config.yml"), siteConfig + extra)
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        logLevelOpt = Some("WARN")
      ))
      check(site)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))

  test("a generated page has no site footer") {
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-footer-page")
    try
      val dir: File = path.toFile
      Files.write(File(dir, "_site_config.yml"), siteConfig)
      Files.write(File(dir, "index.md"), "Home.\n")
      val target: File = File(dir, "_site")
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(target.getAbsolutePath),
        treatErrorsAsWarnings = true,
        logLevelOpt = Some("WARN")
      ))
      site.generate()
      val html: String = Files.read(File(target, "index.html"))
      assert(!html.contains("""class="site-footer""""), html)
      assert(!html.contains("footer-line"), html)
      assert(!html.contains("footer-author"), html)
      assert(!html.contains("mailto:ada@footer.test"), html)
      assert(!html.contains("social-media-list"), html)
      assert(site.license.isEmpty)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
  }

  test("license with a link is a head link") {
    withSite(
      """license:
        |  name: CC BY 4.0
        |  link: http://creativecommons.org/licenses/by/4.0/
        |""".stripMargin
    ) { site =>
      val head: String = HtmlXmlWriterConfig.render(site.license.get)
      assert(head.contains("""<link"""), head)
      assert(head.contains("""rel="license""""), head)
      assert(head.contains("""title="CC BY 4.0""""), head)
      assert(head.contains("""href="http://creativecommons.org/licenses/by/4.0/""""), head)
    }
  }

  test("license name without a link is a head link without href") {
    withSite(
      """license:
        |  name: "  CC by-nc-nd  "
        |""".stripMargin
    ) { site =>
      val head: String = HtmlXmlWriterConfig.render(site.license.get)
      assert(head.contains("""<link"""), head)
      assert(head.contains("""rel="license""""), head)
      assert(head.contains("""title="CC by-nc-nd""""), head)
      assert(!head.contains("href"), head)
    }
  }
