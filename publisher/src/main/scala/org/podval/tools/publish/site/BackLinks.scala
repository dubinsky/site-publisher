package org.podval.tools.publish.site

import org.podval.metadata.Language
import org.podval.tools.publish.markup.Messages
import org.podval.tools.publish.page.{MarkupPage, NamedWindows, Page, PageOrder, StoreIndexes}
import org.podval.xml.Xml
import org.podval.xml.dsl.{*, given}
import scala.collection.mutable

final class BackLinks:
  private val backLinks: mutable.ListBuffer[BackLink] = mutable.ListBuffer.empty
  private var byTarget: Option[Map[Page, List[BackLink]]] = None

  def addBackLinks(backLink: Seq[BackLink]): Unit =
    backLinks ++= backLink
    byTarget = None

  def all: Seq[BackLink] = backLinks.toList

  def html(page: MarkupPage): Option[Xml.Element] =
    val incoming: List[BackLink] = targetIndex.getOrElse(page, Nil)
    val pageBackLinks: Seq[(MarkupPage, List[BackLink])] = incoming
      .filterNot(_.from == page)
      .groupBy(_.from)
      .toSeq
      .sortWith: (left, right) =>
        PageOrder.ordering(left._1).lt(left._1, right._1)

    if page.hasSyntheticContent && !page.isDirectory || pageBackLinks.isEmpty then None else Some:
      given Language.Spec = page.site.languageSpec
      page.withInterfaceLang(div(className := "backlinks",
        h3(Messages.text("pages.backlinks")),
        ul(groupedItems(page, pageBackLinks))
      ))

  private def targetIndex: Map[Page, List[BackLink]] =
    byTarget.getOrElse:
      val built: Map[Page, List[BackLink]] = backLinks.toList.groupBy(_.to.page)
      byTarget = Some(built)
      built

  private def groupedItems(
    page: MarkupPage,
    pageBackLinks: Seq[(MarkupPage, List[BackLink])]
  ): Seq[Xml.Element] =
    StoreIndexes.groupedCollectionItems(page.site, pageBackLinks)(
      collectionOf = (from, _) => StoreIndexes.collectionOf(from),
      titleOf = _._1.title,
      tieOf = item => item._1.publishedPath.toString,
      render = (from, links) => fromItem(from, links)
    )

  private def fromItem(from: MarkupPage, links: List[BackLink]): Xml.Element =
    // First mention that remains on the page. Header-only mentions stay on the document.
    val summaryLink: Xml.Element = links
      .find(!_.inTeiHeader)
      .fold(from.ref())(link => from.ref().setHref(link.context.url))
    li(
      details(
        summary(
          summaryLink,
          span(className := "backlinks-count", links.length.toString)
        ),
        ul(className := "backlinks-list", links.map(link =>
          val context = link.context
          li(
            a(
              href := context.url,
              NamedWindows.targetAttr(from).map(name => target := name),
              context.before,
              " ",
              span(className := "backlink", context.element),
              " ",
              context.after
            )
          )
        ))
      )
    )
