package org.podval.tools.publish.site

import org.podval.metadata.Language
import org.podval.tools.publish.markup.{CategoryTarget, Messages, PageErrorKind}
import org.podval.tools.publish.page.{AuthoredHarvest, FullMarkupPage, MarkupPage, NamedWindows, Page, PageOrder}
import org.podval.xml.Xml
import org.podval.xml.dsl.{*, given}

final class CategoryLink(
  val from: MarkupPage,
  val to: Page,
  val fromInline: Boolean
)

/** Membership from a page's `categories` property to an authored hub.
  * The value is a wiki target, resolved like a body link.
  */
final class Categories:
  private var membershipVar: List[CategoryLink] = Nil
  private var membersByHub: Map[Page, Seq[MarkupPage]] = Map.empty
  private var chipsByFrom: Map[MarkupPage, Seq[Xml.Element]] = Map.empty

  def membership: Seq[CategoryLink] = membershipVar

  // Called from `Site.load` after `Pages.load` has already run `throwIfErrors`.
  // A missing hub is an unresolved link and must not abort generation.
  def resolve(site: Site): Unit =
    membershipVar = site.pages.pages.flatMap:
      case from: MarkupPage =>
        val own: List[CategoryTarget] =
          AuthoredHarvest.ownFrontMatter(from).toList.flatMap(_.categories)
        val inline: List[CategoryTarget] =
          AuthoredHarvest.inlineFrontMatter(from).toList.flatMap(_.categories)
        val (afterOwn, seen) = own.foldLeft((List.empty[CategoryLink], Set.empty[Page])):
          case ((acc, seen), target) =>
            Categories.accept(site, from, target, fromInline = false, acc, seen)
        val (afterInline, _) = inline.foldLeft((afterOwn, seen)):
          case ((acc, seen), target) =>
            Categories.accept(site, from, target, fromInline = true, acc, seen)
        afterInline
      case _ =>
        Nil
    membersByHub = membershipVar
      .groupBy(_.to)
      .view
      .mapValues(_.map(_.from).distinct)
      .toMap
    chipsByFrom = membershipVar
      .filterNot(_.fromInline)
      .groupBy(_.from)
      .view
      .mapValues(_.map(link => Categories.chip(link.to)))
      .toMap

  def chips(from: MarkupPage): Seq[Xml.Element] =
    chipsByFrom.getOrElse(from, Seq.empty)

  def html(page: MarkupPage): Option[Xml.Element] =
    page.asFullMarkupPage.flatMap: full =>
      val members: Seq[MarkupPage] = membersByHub
        .getOrElse(full, Seq.empty)
        .sorted(using PageOrder.ordering(page))
      Option.when(members.nonEmpty):
        given Language.Spec = page.site.languageSpec
        page.withInterfaceLang(div(className := "category-members",
          h3(Messages.text("pages.category")),
          Page.pageList(members)
        ))

object Categories:
  private def chip(page: Page): Xml.Element = a(
    className := "page-category",
    href := page.publicHref(),
    NamedWindows.targetAttr(page).map(name => target := name),
    page.title
  )

  private def accept(
    site: Site,
    from: MarkupPage,
    target: CategoryTarget,
    fromInline: Boolean,
    acc: List[CategoryLink],
    seen: Set[Page]
  ): (List[CategoryLink], Set[Page]) =
    target match
      case CategoryTarget.Blank(_) =>
        (acc, seen)
      case CategoryTarget.Unparsed(raw) =>
        unresolved(site, from, raw)
        (acc, seen)
      case CategoryTarget.Ref(raw, ref) =>
        site.pages.resolve(ref, None, from) match
          case None =>
            unresolved(site, from, raw)
            (acc, seen)
          case Some(link) =>
            val to: Page = link.page.real
            if to == from || seen.contains(to) then (acc, seen)
            else (acc :+ CategoryLink(from, to, fromInline), seen + to)

  private def unresolved(site: Site, from: MarkupPage, raw: String): Unit =
    site.error(
      from.sourcePath.getOrElse(from.path),
      PageErrorKind.Unresolved,
      s"unresolved category '$raw'",
      failsBuild = false
    )
