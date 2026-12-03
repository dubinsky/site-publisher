package org.podval.tools.publish.site

import org.podval.metadata.Language
import org.podval.tools.publish.page.{MarkupPage, NamedWindows, Page, StoreIndexes}
import org.podval.xml.Xml
import org.podval.xml.dsl.{*, given}

final class BackLinks:
  private var backLinks: List[BackLink] = List.empty

  def addBackLinks(backLink: Seq[BackLink]): Unit = backLinks = backLinks.appendedAll(backLink)

  def all: Seq[BackLink] = backLinks

  def html(page: MarkupPage): Option[Xml.Element] =
    val pageBackLinks: Seq[(MarkupPage, List[BackLink])] = backLinks
      .filter(_.to.page == page)
      .filterNot(_.from == page)
      .groupBy(_.from)
      .toSeq
      .sortBy(_._1.title)

    if page.hasSyntheticContent && !page.isDirectory || pageBackLinks.isEmpty then None else Some:
      given Language.Spec = page.site.languageSpec
      page.withInterfaceLang(div(className := "backlinks",
        h3(Messages.text("pages.backlinks")),
        ul(groupedItems(page, pageBackLinks))
      ))

  private def groupedItems(
    page: MarkupPage,
    pageBackLinks: Seq[(MarkupPage, List[BackLink])]
  ): Seq[Xml.Element] =
    given Language.Spec = page.site.languageSpec
    val grouped: Map[Option[Page], Seq[(MarkupPage, List[BackLink])]] =
      pageBackLinks.groupBy((from, _) => StoreIndexes.collectionOf(from))
    val collectionOrder: Seq[Page] =
      StoreIndexes.orderCollections(page.site, grouped.keys.flatten.toSeq)
    collectionOrder.flatMap: collection =>
      grouped.get(Some(collection)).map: members =>
        StoreIndexes.collectionGroup(
          collection,
          Seq(ul(members.sortBy(_._1.title).map((from, links) => fromItem(from, links))))
        )
    ++ grouped.get(None).toSeq.flatMap: members =>
      members.sortBy(_._1.title).map((from, links) => fromItem(from, links))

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
