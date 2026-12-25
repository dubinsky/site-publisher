package org.podval.tools.publish.page

import org.podval.tools.publish.markup

final class ResolvedLink(
  val page: Page,
  val fragment: Option[markup.Link.ToFragment],
  val isIntrapage: Boolean,
  /** Authored query, raw and with its `?`; carried onto the URL as for an asset. */
  val query: Option[String] = None
):
  // An intrapage link with a query keeps the page so that the query is not lost.
  def url: String = withFragment(page.real.publicHref(query = query), _.id, keepPage = query.nonEmpty)
  def title: String = withFragment(page.title, _.title)
  def titleReal: String = withFragment(page.real.title, _.title)

  private def withFragment(
    fromPage: String,
    get: markup.Link.ToFragment => String,
    keepPage: Boolean = false
  ): String = fragment match
    case None => s"$fromPage" // Note: not just "#", to deal with the possibility of being chunked
    case Some(fragment) => (if isIntrapage && !keepPage then "" else fromPage) + s"#${get(fragment)}"
