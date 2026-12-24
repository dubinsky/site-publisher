package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.markup.Messages
import org.podval.tools.publish.path.{Path, UrlPath}
import org.podval.tools.publish.site.Site
import org.podval.tools.publish.util.{Icon, IdGenerator}
import org.podval.xml.Xml
import org.podval.xml.dsl.{*, given}

final class Tags(site: Site) extends SyntheticMarkupPage(site, Path("tags").html):
  override def participation: PageParticipation = PageParticipation(listedInDirectory = true)

  override def titleDefault: String =
    given Language.Spec = site.languageSpec
    Messages.text("pages.tags")

  override protected def descriptionDefault: Option[String] =
    given Language.Spec = site.languageSpec
    Some(Messages.text("pages.byTag"))
  override protected def iconDefault: Icon = Icon.tags

  private def markupPages: List[MarkupPage] = site.pages.pages.collect:
    case markup: MarkupPage => markup

  // Own tags and inline-list tags. `.tags` is own front matter only.
  private def indexedTags(markup: MarkupPage): List[String] =
    AuthoredHarvest.ownFrontMatter(markup).toList.flatMap(_.tags) ++
      AuthoredHarvest.inlineFrontMatter(markup).toList.flatMap(_.tags)

  private def tagsAll: List[String] = markupPages
    .flatMap(indexedTags)
    .distinct
    .sorted

  // Space-to-hyphen slug, then a numeric suffix when two tags share that slug.
  private lazy val tagIds: Map[String, String] =
    tagsAll.foldLeft(Map.empty[String, String] -> Set.empty[String]):
      case ((ids, used), tag) =>
        val id: String = unusedId(IdGenerator.toId(tag), used)
        (ids.updated(tag, id), used + id)
    ._1

  private def unusedId(base: String, used: Set[String]): String =
    if !used.contains(base) then base
    else Iterator.from(2).map(n => s"$base-$n").dropWhile(used.contains).next()

  private def tagId(tag: String): String =
    tagIds.getOrElse(tag, IdGenerator.toId(tag))

  private def withTag(tag: String): List[Page] = markupPages
    .filter(indexedTags(_).contains(tag))
    .sortBy(_.title)

  def tagRef(tag: String): Xml.Element = a(
    className := "page-tag",
    href := UrlPath.encodeUrl(path.toString, Some(tagId(tag))),
    Icon.tag.html,
    tag
  )

  override protected def syntheticContent: Xml.Element =
    given Language.Spec = site.languageSpec
    div(className := "tags",
      h2(Messages.text("pages.tagsAll")),
      p(tagsAll.map(tagRef)),
      h2(Messages.text("pages.byTag")),
      ul(tagsAll.map(tag =>
        li(
          h3(className := "page-tag", id := tagId(tag), tag),
          Page.pageList(withTag(tag), cls = Some("post-link"))
        )
      ))
    )
