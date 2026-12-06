package org.podval.tools.publish.page

import org.podval.tools.publish.site.{Path, Site}
import org.podval.tools.publish.util.Icon
import org.podval.xml.Xml

/** Synthetic `{root}-collections.html` (tree) or `{root}-index.html` (flat collections).
  * A file at this path is rendered above the list. */
final class StoreIndexPage(
  site: Site,
  path: Path,
  val root: Page,
  val kind: StoreIndexPage.Kind
) extends ClosedIndexPage(site, path):
  override def participation: PageParticipation = PageParticipation(
    leafIndex = true,
    absorption = PageParticipation.Absorption.AnyMarkup
  )

  override def titleDefault: String = StoreIndexes.pageTitle(root, kind)

  override protected def iconDefault: Icon = kind match
    case StoreIndexPage.Kind.Tree => Icon.folder
    case StoreIndexPage.Kind.Flat => Icon.list

  override def markupContent: Option[Xml.Element] =
    markupContent(sectionId = None, isTerminal = true)

  override protected def syntheticContent: Xml.Element =
    kind match
      case StoreIndexPage.Kind.Tree => StoreIndexes.tree(root)
      case StoreIndexPage.Kind.Flat => StoreIndexes.flat(root)

object StoreIndexPage:
  enum Kind derives CanEqual:
    case Tree, Flat

  def tree(site: Site, root: Page): StoreIndexPage =
    StoreIndexPage(site, StoreIndexes.pagePath(root, StoreIndexes.collectionsSuffix), root, Kind.Tree)

  def flat(site: Site, root: Page): StoreIndexPage =
    StoreIndexPage(site, StoreIndexes.pagePath(root, StoreIndexes.indexSuffix), root, Kind.Flat)
