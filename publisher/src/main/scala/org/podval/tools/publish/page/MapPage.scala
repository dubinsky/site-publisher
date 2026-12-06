package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.markup.Messages
import org.podval.tools.publish.site.{Path, Site}
import org.podval.tools.publish.util.Icon
import org.podval.xml.Xml

/** Site-wide place map. A file at `map` is rendered above the figure.
  * Points are every `place` with a parseable `geo`, not the members of a `listPlace`. */
final class MapPage(
  site: Site,
  places: Seq[Page]
) extends ClosedIndexPage(site, Path("map").html):
  override def participation: PageParticipation = PageParticipation(
    leafIndex = true,
    leafAlias = true,
    absorption = PageParticipation.Absorption.MarkupProse
  )

  override def titleDefault: String =
    given Language.Spec = site.languageSpec
    Messages.text("map.page")

  override protected def iconDefault: Icon = Icon("map", Icon.Regular)

  override def markupContent: Option[Xml.Element] =
    markupContent(sectionId = None, isTerminal = true)

  override protected def syntheticContent: Xml.Element =
    PlaceMap.render(places).get
