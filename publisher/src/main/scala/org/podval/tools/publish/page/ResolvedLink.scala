package org.podval.tools.publish.page

import org.podval.tools.publish.markup
import org.podval.tools.publish.path.UrlPath

final class ResolvedLink(
  val page: Page,
  val fragment: Option[markup.Link.ToFragment],
  val isIntrapage: Boolean
):
  def url: String = withFragment(UrlPath.encodePath(page.real.publishedPath.toString), _.id)
  def title: String = withFragment(page.title, _.title)
  def titleReal: String = withFragment(page.real.title, _.title)

  private def withFragment(
    fromPage: String,
    get: markup.Link.ToFragment => String
  ): String = fragment match
    case None => s"$fromPage" // Note: not just "#", to deal with the possibility of being chunked
    case Some(fragment) => (if isIntrapage then "" else fromPage) + s"#${get(fragment)}"
