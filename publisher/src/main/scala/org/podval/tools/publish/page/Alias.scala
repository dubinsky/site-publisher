package org.podval.tools.publish.page

import org.podval.tools.publish.path.{Path, UrlPath}
import org.podval.tools.publish.site.Site
import org.podval.tools.publish.util.Icon

final class Alias(
  site: Site,
  val page: Page,
  path: Path
) extends Page(
  site,
  path
) with PageWithContent:
  override def participation: PageParticipation = PageParticipation(listedInDirectory = true)

  override def real: Page = page.real

  override protected def iconDefault: Icon = Icon("link", Icon.Solid)
  
  override def textContent: String =
    val url: String = UrlPath.encodePath(page.path.toString)
    s"""<head><meta http-equiv="Refresh" content="0; URL=$url"/></head>"""

object Alias:
  def apply(site: Site, page: Page, alias: String): Alias =
    new Alias(site, page, page.path.resolveAlias(alias))
