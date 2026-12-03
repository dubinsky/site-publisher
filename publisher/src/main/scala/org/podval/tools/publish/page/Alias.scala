package org.podval.tools.publish.page

import org.podval.tools.publish.markup.HtmlMarkup
import org.podval.tools.publish.site.{Path, Site}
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

  override def isAlias: Boolean = true

  override def real: Page = page.real

  override protected def iconDefault: Icon = Icon("link", Icon.Solid)
  
  override def textContent: String = s"""<head><meta http-equiv="Refresh" content="0; URL=${page.path}"/></head>"""

object Alias:
  def apply(site: Site, page: Page, alias: String): Alias =
    new Alias(site, page, page.path.resolveAlias(alias))

  def apply(site: Site, page: Page, alias: Path): Alias =
    new Alias(site, page, alias.withExtension(HtmlMarkup.extension))
