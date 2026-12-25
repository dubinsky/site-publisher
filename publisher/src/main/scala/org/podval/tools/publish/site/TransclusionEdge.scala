package org.podval.tools.publish.site

import org.podval.metadata.Language
import org.podval.tools.publish.markup.{EntityKind, Messages, Transclusion, WikiLink}
import org.podval.tools.publish.page.{AuthoredTransclusion, FullMarkupPage, MarkupPage, Page, PageContent, PageOrder,
  Region, StoreIndexes}
import org.podval.xml.Xml
import org.podval.xml.dsl.{*, given}
import scala.collection.mutable

final class TransclusionEdge(
  val fromPage: MarkupPage,
  val fromRegion: Region,
  val href: String,
  val target: TransclusionEdge.Target
)

object TransclusionEdge:
  enum Target derives CanEqual:
    /** `Pages.resolve` returned None. Not a `Source`. */
    case UnresolvedHref
    case Ok(page: FullMarkupPage, region: Region)
    case UnresolvedFragment
    case MissingPage
    case NonAuthored

final class TransclusionEdges:
  private var edges: List[TransclusionEdge] = List.empty
  private val cache: mutable.HashMap[(Page, Region), Option[Xml.Element]] = mutable.HashMap.empty

  def add(more: Seq[TransclusionEdge]): Unit = edges = edges.appendedAll(more)

  def all: Seq[TransclusionEdge] = edges

  def cached(key: (Page, Region))(compute: => Option[Xml.Element]): Option[Xml.Element] =
    cache.getOrElseUpdate(key, compute)

  def harvest(from: MarkupPage, content: PageContent): Seq[TransclusionEdge] =
    content.xml.gather: element =>
      if !WikiLink.isTranscluded(element) then None
      else element.getHref.filterNot(Transclusion.isObsidianBase).map: href =>
        val fromRegion: Region = Region.hostOf(element, content)
        val kind: Option[EntityKind] = EntityKind.forClass(element)
        val target: TransclusionEdge.Target =
          from.site.pages.resolve(href, kind, from, Some(content.source.sourcePath)) match
            case None =>
              TransclusionEdge.Target.UnresolvedHref
            case Some(link) =>
              AuthoredTransclusion(link, href) match
                case AuthoredTransclusion.Source.Ok(page, region, _) =>
                  TransclusionEdge.Target.Ok(page, region)
                case AuthoredTransclusion.Source.UnresolvedFragment =>
                  TransclusionEdge.Target.UnresolvedFragment
                case AuthoredTransclusion.Source.MissingPage =>
                  TransclusionEdge.Target.MissingPage
                case AuthoredTransclusion.Source.NonAuthored =>
                  TransclusionEdge.Target.NonAuthored
        TransclusionEdge(
          fromPage = from,
          fromRegion = fromRegion,
          href = href,
          target = target
        )

  def html(page: MarkupPage): Option[Xml.Element] =
    if page.hasSyntheticContent && !page.isDirectory then None
    else
      val hosts: Seq[MarkupPage] = edges
        .filter: edge =>
          edge.target match
            case TransclusionEdge.Target.Ok(to, _) => (to: Page) == (page: Page)
            case _ => false
        .filterNot(_.fromPage == page)
        .map(_.fromPage)
        .distinct
        .sorted(using PageOrder.ordering(page))
      if hosts.isEmpty then None
      else Some:
        given Language.Spec = page.site.languageSpec
        page.withInterfaceLang(div(className := "embedded-in",
          h3(Messages.text("pages.embedded")),
          ul(grouped(page, hosts))
        ))

  private def grouped(page: MarkupPage, hosts: Seq[MarkupPage]): Seq[Xml.Element] =
    StoreIndexes.groupedCollectionItems(page.site, hosts)(
      collectionOf = from => StoreIndexes.collectionOf(from),
      titleOf = _.title,
      tieOf = _.publishedPath.toString,
      render = from => li(from.ref())
    )
