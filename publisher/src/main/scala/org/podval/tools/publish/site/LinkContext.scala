package org.podval.tools.publish.site

import org.podval.tools.publish.markup.PlainText
import org.podval.tools.publish.page.ResolvedLink
import org.podval.xml.Xml

final class LinkContext private(
  val url: String,
  val before: String,
  val element: String,
  val after: String
)

object LinkContext:
  def apply(
    toFrom: ResolvedLink,
    element: Xml.Element,
    before: Xml.Nodes,
    after: Xml.Nodes
  ): LinkContext = new LinkContext(
    url = toFrom.url,
    before = shortenContext(isBefore = true, contextText(before)),
    element = element.getText,
    after = shortenContext(isBefore = false, contextText(after))
  )

  /** Visible text only: skip `*-tip` subtrees (dates, footnotes, glossary, citations). */
  private def contextText(nodes: Xml.Nodes): String =
    nodes.map(nodeText).mkString

  private def nodeText(node: Xml.Node): String =
    node.asElement match
      case None => node.getText
      case Some(element) if PlainText.isTip(element) => ""
      case Some(element) => contextText(element.getChildren)

  private val contextLengthHalf: Int = 60

  private def shortenContext(isBefore: Boolean, string: String): String =
    if string.length <= contextLengthHalf then string else if isBefore then
      val result = string.substring(string.length - contextLengthHalf)
      "..." + result.trim
    else
      val result = string.substring(0, contextLengthHalf)
      result.trim + "..."

