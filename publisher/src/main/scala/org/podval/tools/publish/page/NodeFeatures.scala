package org.podval.tools.publish.page

import org.podval.tools.publish.markup.{EntityKind, Link, WikiLink}
import org.podval.xml.{Xml, XmlElement}

private[publish] enum Apparatus derives CanEqual:
  case Add, Del, See
  def token: String = this match
    case Add => "add"
    case Del => "del"
    case See => "see"

private[publish] object Apparatus:
  def fromToken(token: String): Option[Apparatus] =
    values.find(_.token == token)

/** Choice, apparatus, and unresolved citation hrefs on one tree. Not glossary. */
private[publish] final class NodeFeatures(
  val choice: Boolean,
  val apparatus: Set[Apparatus],
  val citations: Seq[NodeFeatures.Citation]
):
  def union(other: NodeFeatures): NodeFeatures = NodeFeatures(
    choice || other.choice,
    apparatus.union(other.apparatus),
    citations ++ other.citations
  )

private[publish] object NodeFeatures:
  final class Citation(val href: String, val kind: Option[EntityKind])

  val empty: NodeFeatures = NodeFeatures(false, Set.empty, Nil)

  /** Same node tests as the old site walk. Stop at `code` and do not enter it.
    * A direct `teiHeader` is skipped only when `skipDirectHeader` and the root is `TEI`.
    */
  def scan(root: Xml.Element, skipDirectHeader: Boolean, recordCitations: Boolean): NodeFeatures =
    var choice: Boolean = false
    var apparatus: Set[Apparatus] = Set.empty
    var citations: List[Citation] = Nil
    def visit(element: Xml.Element, dropChildHeader: Boolean): Unit =
      if !element.isNamed(XmlElement.Code.localName) then
        if element.isNamed("choice") then choice = true
        if element.isElement(XmlElement.Span) then
          element.get("data-apparatus").flatMap(Apparatus.fromToken) match
            case Some(kind) => apparatus = apparatus + kind
            case None => ()
        if recordCitations && Link.isInternal(element) && !WikiLink.isTranscluded(element) then
          element.getHref.foreach: href =>
            citations = Citation(
              href,
              EntityKind.values.find(entityKind => element.hasClass(entityKind.nameElement))
            ) :: citations
        element.childElements.foreach: child =>
          if !(dropChildHeader && child.isNamed("teiHeader")) then visit(child, dropChildHeader = false)
    val dropDirectHeader: Boolean = skipDirectHeader && root.isNamed("TEI")
    visit(root, dropDirectHeader)
    NodeFeatures(choice, apparatus, citations.reverse)

  def fromElements(elements: Seq[Xml.Element], recordCitations: Boolean): NodeFeatures =
    elements.foldLeft(empty)((acc, element) =>
      acc.union(scan(element, skipDirectHeader = false, recordCitations))
    )

/** Prepared-tree features. `teiHeaderOnly` is used only when the document still publishes that header. */
private[publish] final class LocalFeatures(
  val glossary: Boolean,
  val published: NodeFeatures,
  val teiHeaderOnly: NodeFeatures
)

private[publish] object LocalFeatures:
  val empty: LocalFeatures = LocalFeatures(false, NodeFeatures.empty, NodeFeatures.empty)
