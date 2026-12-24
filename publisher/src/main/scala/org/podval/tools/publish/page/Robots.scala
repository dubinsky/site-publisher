package org.podval.tools.publish.page

import org.podval.tools.publish.path.{Path, UrlPath}
import org.podval.tools.publish.site.Site
import org.podval.tools.publish.util.Icon

object Robots:
  val path: Path = Path("robots").withExtension("txt")
  
final class Robots(site: Site) extends SyntheticAsset(site, Robots.path):
  override protected def iconDefault: Icon = Icon("robot", Icon.Solid)

  override def textContent: String =
    s"""User-agent: *
       |Allow: /
       |Sitemap: ${site.https(UrlPath.encodePath(Sitemap.path.toString))}
       |""".stripMargin
