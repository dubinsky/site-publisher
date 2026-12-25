package org.podval.tools.publish.markup

import org.podval.tools.publish.TempSite
import org.podval.tools.publish.site.Site
import org.podval.xml.XmlElement
import org.scalatest.funsuite.AnyFunSuite

final class AssetRefSpec extends AnyFunSuite:
  private val files: Map[String, String] = Map(
    "_site_config.yml" ->
      """title: Asset Fixture
        |description: AssetRef tests
        |domain: asset.test
        |author: Test
        |email: test@asset.test
        |""".stripMargin,
    "pixel.svg" ->
      """<svg xmlns="http://www.w3.org/2000/svg" width="1" height="1"/>""",
    "assets/dot.svg" ->
      """<svg xmlns="http://www.w3.org/2000/svg" width="1" height="1"/>""",
    "index.md" ->
      """---
        |title: Home
        |---
        |![root](pixel.svg)
        |![bust](pixel.svg?v=2)
        |![frag](pixel.svg?v=2#x)
        |""".stripMargin,
    "nested/page.md" ->
      """---
        |title: Nested
        |---
        |Markdown path: ![local](pixel.svg)
        |Wiki name: ![[pixel.svg]]
        |Wiki path: ![[assets/dot.svg]]
        |""".stripMargin,
    "chunked.md" ->
      """---
        |title: Chunked
        |chunk: true
        |chunk-depth: 2
        |---
        |Preamble ![p](pixel.svg)
        |
        |## Alpha
        |
        |![a](pixel.svg)
        |""".stripMargin
  )

  private def withSite(body: Site => Unit): Unit =
    TempSite.withSite(files): (site, _) =>
      body(site)

  private def html(site: Site, relative: String): String =
    TempSite.html(site.targetDirectory, relative)

  test("markdown image src at site root is rewritten to /pixel.svg") {
    withSite: site =>
      val page: String = html(site, "index.html")
      assert(page.contains("""src="/pixel.svg""""), page)
      assert(!page.contains("""unresolved-asset"""), page)
  }

  test("an asset query string stays on the rewritten URL") {
    withSite: site =>
      val page: String = html(site, "index.html")
      assert(page.contains("""src="/pixel.svg?v=2""""), page)
      assert(page.contains("""src="/pixel.svg?v=2#x""""), page)
      assert(!page.contains("""unresolved-asset"""), page)
  }

  test("markdown path from a nested page does not basename-search") {
    withSite: site =>
      val page: String = html(site, "nested/page.html")
      assert(page.contains("""src="pixel.svg""""), page)
      assert(page.contains("""unresolved-asset"""), page)
      val errors: String = html(site, "errors.html")
      assert(errors.contains("missing asset"), errors)
      assert(errors.contains("pixel.svg"), errors)
  }

  test("wiki embed finds a bare filename anywhere and a vault path from root") {
    withSite: site =>
      val page: String = html(site, "nested/page.html")
      assert(page.contains("""src="/pixel.svg""""), page)
      assert(page.contains("""src="/assets/dot.svg""""), page)
      assert(!page.contains("data-wiki-embed"), page)
  }

  test("chunked pages keep the site-root asset path") {
    withSite: site =>
      val toc: String = html(site, "chunked/index.html")
      assert(toc.contains("""src="/pixel.svg""""), toc)
      val alpha: String = html(site, "chunked/Alpha.html")
      assert(alpha.contains("""src="/pixel.svg""""), alpha)
      val full: String = html(site, "chunked.html")
      assert(full.contains("""src="/pixel.svg""""), full)
  }

  test("resourceAttr is src/data on media IR only") {
    assert(AssetRef.resourceAttr(org.podval.xml.Xml.element(XmlElement.Img)).contains("src"))
    assert(AssetRef.resourceAttr(org.podval.xml.Xml.element("video")).contains("src"))
    assert(AssetRef.resourceAttr(org.podval.xml.Xml.element("object")).contains("data"))
    assert(AssetRef.resourceAttr(org.podval.xml.Xml.element("iframe")).isEmpty)
    assert(AssetRef.resourceAttr(org.podval.xml.Xml.element(XmlElement.A)).isEmpty)
  }
