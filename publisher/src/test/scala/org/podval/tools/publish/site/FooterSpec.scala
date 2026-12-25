package org.podval.tools.publish.site

import org.podval.tools.publish.TempSite
import org.podval.xml.HtmlXmlWriterConfig
import org.scalatest.funsuite.AnyFunSuite

final class FooterSpec extends AnyFunSuite:
  private val siteConfig: String =
    """title: Footer Fixture
      |description: aligned description
      |domain: footer.test
      |author: Ada Lovelace
      |email: ada@footer.test
      |""".stripMargin

  private def withSite(extra: String)(check: Site => Unit): Unit =
    TempSite.withDirectory(Map("_site_config.yml" -> (siteConfig + extra))): (site, _, _) =>
      check(site)

  test("a generated page has no site footer") {
    TempSite.withSite(Map(
      "_site_config.yml" -> siteConfig,
      "index.md" -> "Home.\n"
    )): (site, target) =>
      val html: String = TempSite.htmlRaw(target, "index.html")
      assert(!html.contains("""class="site-footer""""), html)
      assert(!html.contains("footer-line"), html)
      assert(!html.contains("footer-author"), html)
      assert(!html.contains("mailto:ada@footer.test"), html)
      assert(!html.contains("social-media-list"), html)
      assert(site.license.isEmpty)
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
