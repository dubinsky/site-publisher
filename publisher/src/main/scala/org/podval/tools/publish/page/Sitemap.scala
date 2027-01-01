package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.markup.{HtmlMarkup, Messages}
import org.podval.tools.publish.path.{Path, UrlPath}
import org.podval.tools.publish.site.{Seo, Site}
import org.podval.tools.publish.util.Icon
import org.podval.xml.{Xml, XmlNs}
import org.podval.xml.dsl.{*, given}

object Sitemap:
  val path: Path = Path("sitemap").withExtension("xml")
  
  def sitemapLink(using Language.Spec): Xml.Element = link(
    rel := "sitemap",
    `type` := "application/xml",
    titleAttr := Messages.text("pages.sitemap"),
    href := UrlPath.encodePath(path.toString)
  )

final class Sitemap(site: Site) extends SyntheticXmlAsset(site, Sitemap.path):
  override protected def iconDefault: Icon = Icon("map", Icon.Regular)

  override def xmlContent: Xml.Element =
    val xsi: String = "http://www.w3.org/2001/XMLSchema-instance"
    val location: String =
      "http://www.sitemaps.org/schemas/sitemap/0.9 http://www.sitemaps.org/schemas/sitemap/0.9/sitemap.xsd"
    val sitemapNs: String = "http://www.sitemaps.org/schemas/sitemap/0.9"
    val sitemap: XmlNs = XmlNs(Some(sitemapNs), Map("xsi" -> xsi))
    element(
      sitemap,
      "urlset",
      attr("xsi:schemaLocation") := location,
      urls(sitemap)
    )

  private def urls(sitemap: XmlNs): List[Xml.Element] = site
    .pages
    .pages
    .filter(_.path.extension.contains(HtmlMarkup.extension))
    .filterNot(_.isAlias)
    .filterNot(underAssets)
    .filterNot(_.path.toString == "/errors.html")
    .filterNot(_.path.toString == "/404.html")
    .filterNot(_.noindex)
    .map: page =>
      val loc: Xml.Element = element(sitemap, "loc", Seo.canonical(page))
      // Date format: 2009-08-07T14:30:00-04:00
      val lastmod: Option[Xml.Element] = page.updatedAt.map: date =>
        element(sitemap, "lastmod", date.toString)
      element(sitemap, "url", Seq(loc) ++ lastmod.toSeq)

  /** `/assets/index.html` and HTML nested under it. `/assets.html` is a different page. */
  private def underAssets(page: Page): Boolean =
    page.path.path.headOption.contains("assets") && page.path.path.length > 1
