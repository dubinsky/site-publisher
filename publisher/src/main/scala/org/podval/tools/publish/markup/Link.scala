package org.podval.tools.publish.markup

import org.podval.xml.{CssClass, Xml}

object Link:
  object InternalLinkClass extends CssClass("internal-link")

  object UnresolvedLinkClass extends CssClass("unresolved-link")

  def isInternal(element: Xml.Element): Boolean = element.isA && element.has(InternalLinkClass)

  def sameDocumentId(href: String): Option[String] =
    Option.when(href.startsWith("#"))(href.drop(1)).filter(_.nonEmpty)

  def resolveFragment(blocks: WikiBlocks, toc: Toc, ids: Ids, fragment: String): Option[ToFragment] =
    val trimmed: String = fragment.trim
    if trimmed.startsWith("^") then blocks.resolve(id = trimmed.drop(1).trim)
    else if trimmed.contains("#") then toc.resolveSection(names = trimmed.split('#').map(_.trim).toSeq)
    else ids.resolve(trimmed).orElse(toc.resolveSection(names = Seq(trimmed)))

  sealed abstract class ToFragment:
    def title: String
    def id: String

  final class ToBlock(block: WikiBlock) extends ToFragment:
    override def id: String = block.id
    override def title: String = s"^${block.id}"

  final class ToSection(sections: Seq[Section]) extends ToFragment:
    override def id: String = sections.last.id
    override def title: String = sections.map(_.title).mkString("#")

  final class ToId(override val id: String) extends ToFragment:
    override def title: String = s"#$id"
