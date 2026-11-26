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

  private def withFooter(extra: String)(check: (Site, String) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-footer")
    try
      val dir: File = path.toFile
      Files.write(File(dir, "_site_config.yml"), siteConfig + extra)
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        logLevelOpt = Some("WARN")
      ))
      check(site, HtmlXmlWriterConfig.render(site.siteFooter))
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))

  private def anchors(html: String): Seq[String] =
    """(?s)<a\b[^>]*>.*?</a>""".r.findAllIn(html).toSeq

  private def assertLine(html: String): Unit =
    assert(html.contains("""class="footer-line""""), html)
    assert(html.contains("""class="footer-author""""), html)
    assert(!html.contains("footer-col"), html)
    assert(!html.contains("social-media-list"), html)
    assert(!html.contains("contact-list"), html)
    assert(!html.contains("""rel="me""""), html)
    assert(!html.contains("footer-description"), html)
    assert(!html.contains("footer-feed"), html)
    assert(!html.contains("Footer Fixture"), html)
    assert(!html.contains("aligned description"), html)

  private def assertBefore(html: String, earlier: String, later: String): Unit =
    val left: Int = html.indexOf(earlier)
    val right: Int = html.indexOf(later)
    assert(left >= 0 && right > left, html)

  // The HTML writer wraps text nodes at the page width; spaces still collapse in a browser.
  private def compact(html: String): String =
    html.replaceAll("\\s+", " ").replace("= ", "=")

  test("author and email stay when attribution and license are absent") {
    withFooter("") { (site, html) =>
      assertLine(html)
      assert(html.contains("""<span class="footer-author">Ada Lovelace</span>"""), html)
      assert(html.contains("""href="mailto:ada@footer.test""""), html)
      assertBefore(html, "Ada Lovelace", "mailto:ada@footer.test")
      assert(!html.contains("footer-heading"), html)
      assert(!html.contains("<h2"), html)
      assert(!html.contains("<p"), html)
      assert(site.license.isEmpty)
      assert(anchors(html).size == 1, html)
    }
  }

  test("author, email, party, and license stay in that order") {
    withFooter(
      """attribution:
        |  name: the Open Torah Project
        |  link: http://www.opentorah.org/
        |license:
        |  name: CC BY 4.0
        |  link: http://creativecommons.org/licenses/by/4.0/
        |""".stripMargin
    ) { (site, html) =>
      assertLine(html)
      assertBefore(html, "Ada Lovelace", "mailto:ada@footer.test")
      assertBefore(html, "mailto:ada@footer.test", "the Open Torah Project")
      assertBefore(html, "the Open Torah Project", "CC BY 4.0")
      val links: Seq[String] = anchors(html)
      assert(links.size == 3, links)
      assert(links.head.contains("""href="mailto:ada@footer.test""""), links.head)
      assert(links(1).contains("""href="http://www.opentorah.org/""""), links(1))
      assert(links(1).contains("the Open Torah Project"), links(1))
      assert(!links(1).contains("rel="), links(1))
      assert(!links(1).contains("target"), links(1))
      assert(links(2).contains("""rel="license""""), links(2))
      assert(links(2).contains("""href="http://creativecommons.org/licenses/by/4.0/""""), links(2))
      assert(links(2).contains("CC BY 4.0"), links(2))
      val head: String = HtmlXmlWriterConfig.render(site.license.get)
      assert(head.contains("""<link"""), head)
      assert(head.contains("""rel="license""""), head)
      assert(head.contains("""title="CC BY 4.0""""), head)
      assert(head.contains("""href="http://creativecommons.org/licenses/by/4.0/""""), head)
    }
  }

  test("attribution without a license is an anchor and adds no head license link") {
    withFooter(
      """attribution:
        |  name: the Open Torah Project
        |  link: http://www.opentorah.org/
        |""".stripMargin
    ) { (site, html) =>
      assertLine(html)
      assertBefore(html, "mailto:ada@footer.test", "the Open Torah Project")
      val links: Seq[String] = anchors(html)
      assert(links.size == 2, links)
      assert(links(1).contains("""href="http://www.opentorah.org/""""), links(1))
      assert(links(1).contains("the Open Torah Project"), links(1))
      assert(!links(1).contains("rel="), links(1))
      assert(!links(1).contains("target"), links(1))
      assert(!html.contains("CC BY"), html)
      assert(site.license.isEmpty)
    }
  }

  test("attribution without a link is a span") {
    withFooter(
      """attribution:
        |  name: the Open Torah Project
        |license:
        |  name: CC BY 4.0
        |  link: http://creativecommons.org/licenses/by/4.0/
        |""".stripMargin
    ) { (site, html) =>
      assertLine(html)
      val flat: String = compact(html)
      assert(flat.contains("<span>the Open Torah Project</span>"), flat)
      assertBefore(flat, "mailto:ada@footer.test", "the Open Torah Project")
      assertBefore(flat, "the Open Torah Project", "CC BY 4.0")
      val links: Seq[String] = anchors(html)
      assert(links.size == 2, links)
      assert(links.head.contains("""href="mailto:ada@footer.test""""), links.head)
      assert(links(1).contains("""rel="license""""), links(1))
      assert(links(1).replaceAll("\\s+", " ").contains("CC BY 4.0"), links(1))
      assert(!links(1).contains("the Open Torah Project"), links(1))
      assert(site.license.nonEmpty)
    }
  }

  test("license name without a link is a trimmed span and a head link without href") {
    withFooter(
      """license:
        |  name: "  CC by-nc-nd  "
        |""".stripMargin
    ) { (site, html) =>
      assertLine(html)
      val flat: String = compact(html)
      assert(flat.contains("<span>CC by-nc-nd</span>"), flat)
      assertBefore(flat, "mailto:ada@footer.test", "CC by-nc-nd")
      assert(!html.contains("  CC"), html)
      val links: Seq[String] = anchors(html)
      assert(links.size == 1, links)
      assert(links.head.contains("""href="mailto:ada@footer.test""""), links.head)
      assert(!links.head.contains("CC by-nc-nd"), links.head)
      val head: String = HtmlXmlWriterConfig.render(site.license.get)
      assert(head.contains("""<link"""), head)
      assert(head.contains("""rel="license""""), head)
      assert(head.contains("""title="CC by-nc-nd""""), head)
      assert(!head.contains("href"), head)
    }
  }
