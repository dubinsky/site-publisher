package org.podval.tools.publish.markup

import org.podval.xml.{CssClass, Xml}

object Link:
  object InternalLinkClass extends CssClass("internal-link")

  object UnresolvedLinkClass extends CssClass("unresolved-link")

  def isInternal(element: Xml.Element): Boolean = element.isA && element.has(InternalLinkClass)

  def sameDocumentId(href: String): Option[String] =
    Option.when(href.startsWith("#"))(href.drop(1)).filter(_.nonEmpty)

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
