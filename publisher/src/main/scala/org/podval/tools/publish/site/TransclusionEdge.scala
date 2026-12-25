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
  private val edges: mutable.ListBuffer[TransclusionEdge] = mutable.ListBuffer.empty
  private val cache: mutable.HashMap[(Page, Region), Option[Xml.Element]] = mutable.HashMap.empty
  private var hostsByTarget: Option[Map[Page, Seq[MarkupPage]]] = None

  def add(more: Seq[TransclusionEdge]): Unit =
    edges ++= more
    hostsByTarget = None

  def all: Seq[TransclusionEdge] = edges.toList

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
      val hosts: Seq[MarkupPage] = hostIndex
        .getOrElse(page, Seq.empty)
        .filterNot(_ == page)
        .sorted(using PageOrder.ordering(page))
      if hosts.isEmpty then None
      else Some:
        given Language.Spec = page.site.languageSpec
        page.withInterfaceLang(div(className := "embedded-in",
          h3(Messages.text("pages.embedded")),
          ul(grouped(page, hosts))
        ))

  private def hostIndex: Map[Page, Seq[MarkupPage]] =
    hostsByTarget.getOrElse:
      val built: Map[Page, Seq[MarkupPage]] = edges.toList
        .flatMap: edge =>
          edge.target match
            case TransclusionEdge.Target.Ok(to, _) => Some((to: Page) -> edge.fromPage)
            case _ => None
        .groupMap(_._1)(_._2)
        .view
        .mapValues(_.distinct)
        .toMap
      hostsByTarget = Some(built)
      built

  private def grouped(page: MarkupPage, hosts: Seq[MarkupPage]): Seq[Xml.Element] =
    StoreIndexes.groupedCollectionItems(page.site, hosts)(
      collectionOf = from => StoreIndexes.collectionOf(from),
      titleOf = _.title,
      tieOf = _.publishedPath.toString,
      render = from => li(from.ref())
    )
