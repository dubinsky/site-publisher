package org.podval.tools.publish.page

import org.podval.tools.publish.path.Path
import org.podval.tools.publish.site.Site
import org.podval.xml.Xml
import org.podval.xml.dsl.{*, given}

abstract class ClosedIndexPage(site: Site, path: Path) extends SyntheticMarkupPage(site, path):
  final override def parent: Option[DirectoryPage] = None

  final override def pageHeader: Option[Xml.Element] = Some(closedIndexHeader)

  protected def closedIndexHeader: Xml.Element =
    header(className := "page-header",
      h1(className := "page-title", title)
    )
