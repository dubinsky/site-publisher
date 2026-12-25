package org.podval.tools.publish.page

import org.podval.tools.publish.markup.HtmlMarkup
import org.podval.tools.publish.path.{Href, Path}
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
  override def participation: PageParticipation = PageParticipation.Listed

  override def real: Page = page.real

  override protected def iconDefault: Icon = Icon("link", Icon.Solid)
  
  override def textContent: String =
    val target: String = page.publicHref()
    val canonical: String = site.https(page.publicHref())
    val title: String = escape(page.title)
    val lang: String = escape(site.language.htmlToken)
    s"""<!DOCTYPE html>
       |<html lang="$lang">
       |<head>
       |<meta charset="utf-8"/>
       |<title>$title</title>
       |<link rel="canonical" href="${escape(canonical)}"/>
       |<meta http-equiv="Refresh" content="0; URL=${escape(target)}"/>
       |</head>
       |<body>
       |<p><a href="${escape(target)}">$title</a></p>
       |</body>
       |</html>
       |""".stripMargin

  private def escape(text: String): String =
    text
      .replace("&", "&amp;")
      .replace("<", "&lt;")
      .replace(">", "&gt;")
      .replace("\"", "&quot;")

object Alias:
  def apply(site: Site, page: Page, alias: String): Alias =
    fromHref(site, page, Href.parse(alias))

  def fromHref(site: Site, page: Page, alias: Href): Alias =
    new Alias(site, page, page.path.resolveFrom(alias).withExtension(HtmlMarkup.extension))
