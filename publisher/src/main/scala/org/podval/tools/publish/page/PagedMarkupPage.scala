package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.markup.Messages
import org.podval.tools.publish.util.Icon
import org.podval.xml.Xml

/** One batch of the posts listing. Page 1 stays `/posts.html`. */
final class PagedMarkupPage(
  postsPage: Posts,
  val batchIndex: Int,
  name: String
) extends MarkupPage(
  postsPage.site,
  postsPage.path.add(name).html
):
  override def participation: PageParticipation = PageParticipation.Listed

  override def markupContent: Option[Xml.Element] = postsPage.markupContent

  override def titleDefault: String =
    given Language.Spec = postsPage.site.languageSpec
    Messages.text("pages.pageN", "title" -> postsPage.title, "n" -> batchIndex)

  override def hasSyntheticContent: Boolean = true

  override protected def syntheticContentOpt: Option[Xml.Element] =
    Some(postsPage.batchContent(batchIndex))

  override protected def iconDefault: Icon = postsPage.icon

  override def pageHeader: Option[Xml.Element] = postsPage.pageHeader

  override def up: Option[Page] = Some(postsPage)

  override def prev: Option[Page] =
    val all: Seq[Page] = postsPage.pager
    val i: Int = all.indexWhere(_.path == path)
    Option.when(i > 0)(all(i - 1))

  override def next: Option[Page] =
    val all: Seq[Page] = postsPage.pager
    val i: Int = all.indexWhere(_.path == path)
    Option.when(i >= 0 && i < all.length - 1)(all(i + 1))

  override def pagerPrev: Option[Page] = prev
  override def pagerNext: Option[Page] = next
