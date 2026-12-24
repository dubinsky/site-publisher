package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.markup.Messages
import org.podval.tools.publish.path.Path
import org.podval.tools.publish.site.Site
import org.podval.tools.publish.util.Icon
import org.podval.xml.Xml
import org.podval.xml.dsl.{*, given}

final class NotFound(site: Site) extends SyntheticMarkupPage(site, NotFound.path):
  override def participation: PageParticipation = PageParticipation(listedInDirectory = false)

  override def titleDefault: String =
    given Language.Spec = site.languageSpec
    Messages.text("pages.notFound")

  override protected def descriptionDefault: Option[String] =
    given Language.Spec = site.languageSpec
    Some(Messages.text("pages.notFoundBody"))

  override protected def iconDefault: Icon = Icon("circle-question", Icon.Solid)

  override protected def syntheticContent: Xml.Element =
    given Language.Spec = site.languageSpec
    div(
      className := "site-not-found",
      p(Messages.text("pages.notFoundBody"))
    )

object NotFound:
  val path: Path = Path("404").html
