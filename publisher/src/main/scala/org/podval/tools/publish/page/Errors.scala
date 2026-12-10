package org.podval.tools.publish.page

import org.podval.tools.publish.markup.PageErrorKind
import org.podval.tools.publish.path.Path
import org.podval.tools.publish.site.{PageError, Site}
import org.podval.tools.publish.util.Icon
import org.podval.xml.Xml
import org.podval.xml.dsl.{*, given}

final class Errors(site: Site) extends SyntheticMarkupPage(site, Path("errors").html):
  override def participation: PageParticipation = PageParticipation(listedInDirectory = true)

  override def titleDefault: String = "Errors"
  override protected def descriptionDefault: Option[String] = Some("Site errors by kind")
  override protected def iconDefault: Icon = Icon.errors

  override protected def syntheticContent: Xml.Element =
    val byKind: Map[PageErrorKind, List[PageError]] = site.errorLog.entries.groupBy(_.kind)
    val kinds: List[PageErrorKind] = PageErrorKind.all.intersect(byKind.keys.toList)
    val toc: Xml.Element = ul(
      className := "site-errors-toc",
      kinds.map(kind => li(a(href := s"#${kind.id}", kind.toString)))
    )
    div(
      className := "site-errors",
      id := "site-errors",
      Option.when(kinds.length > 1)(toc),
      kinds.map(kind =>
        div(
          className := "kind",
          id := kind.id,
          h2(kind.toString),
          ul(byKind(kind).map(error => li(error.message)))
        )
      )
    )

