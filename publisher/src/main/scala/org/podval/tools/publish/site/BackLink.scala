package org.podval.tools.publish.site

import org.podval.tools.publish.markup.{EntityKind, Ids, WikiLink}
import org.podval.tools.publish.page.{Link, MarkupPage}
import org.podval.xml.Xml

final class BackLink private(
  val to: Link,
  val from: MarkupPage,
  val kind: Option[EntityKind],
  val context: LinkContext,
  val inTeiHeader: Boolean
)

object BackLink:
  def apply(
    element: Xml.Element, 
    parent: Xml.Element,
    from: MarkupPage,
    ids: Ids,
    inTeiHeader: Boolean
  ): Option[BackLink] =
    val kind: Option[EntityKind] = EntityKind.values.find(entityKind => element.hasClass(entityKind.nameElement))
    if WikiLink.isTranscluded(element) then None
    else
      for
        ref <- element.getHref
        to <- from.site.pages.resolve(ref, kind, from)
        id <- element.getId
      yield
        val toFrom: Link = Link(from, fragment = ids.resolve(id), isIntrapage = false)
        val (before: Xml.Nodes, tail: Xml.Nodes) = parent.getChildren.span(_ ne element)

        new BackLink(
          to = to,
          from = from,
          kind = kind,
          context = LinkContext(
            toFrom = toFrom,
            before = before,
            element = element,
            after = tail.tail
          ),
          inTeiHeader = inTeiHeader
        )

