package org.podval.tools.publish.page

import org.podval.tools.publish.markup
import org.podval.tools.publish.markup.WikiBlock
import org.podval.xml.Xml

enum Region derives CanEqual:
  case Whole
  case Preamble
  case Section(id: String)
  case Block(id: String)

  /** Strict (irreflexive) containment on `on`. */
  def contains(other: Region, on: PageContent): Boolean =
    this match
      case Region.Whole =>
        other match
          case Region.Whole => false
          case _ => true
      case Region.Preamble =>
        other match
          case Region.Block(id) => on.ids.sectionOf(id).isEmpty
          case _ => false
      case Region.Section(id) =>
        val nested: Seq[String] = on.toc.flatten.find(_.id == id).toSeq.flatMap(_.flatten).map(_.id)
        other match
          case Region.Section(otherId) => nested.contains(otherId)
          case Region.Block(blockId) =>
            on.ids.sectionOf(blockId).exists(sid => sid == id || nested.contains(sid))
          case _ => false
      case Region.Block(_) => false

object Region:
  val maxHops: Int = 32

  def wouldReenter(
    stack: List[(Page, Region)],
    page: Page,
    target: Region,
    content: PageContent
  ): Boolean =
    stack.exists: (openPage, open) =>
      openPage == page && (target == open || target.contains(open, content))

  def ofLinkFragment(
    content: PageContent,
    fragment: Option[markup.Link.ToFragment],
    requested: Boolean
  ): Option[Region] =
    fragment match
      case None => Option.when(!requested)(Whole)
      case Some(section: markup.Link.ToSection) => Some(Section(section.id))
      case Some(block: markup.Link.ToBlock) => Some(Block(block.id))
      case Some(toId: markup.Link.ToId) =>
        content.xml.elements(_.getId.contains(toId.id)).headOption.map: el =>
          if org.podval.tools.publish.markup.Section.is(el) then Section(toId.id) else Block(toId.id)

  def hostOf(anchor: Xml.Element, content: PageContent): Region =
    val id: Option[String] = anchor.getId.filter(_.nonEmpty)
    val found: Seq[Region] = content.xml.gatherWithContext(
      gatherElement = (element, context) =>
        Option.when(id.exists(element.getId.contains)):
          context match
            case Some(ctx) if WikiBlock.is(ctx) =>
              Block(ctx.getId.getOrElse(element.getId.getOrElse("")))
            case Some(ctx) if org.podval.tools.publish.markup.Section.is(ctx) =>
              Section(ctx.getId.getOrElse(element.getId.getOrElse("")))
            case _ =>
              Preamble
      ,
      isContext = el => org.podval.tools.publish.markup.Section.is(el) || WikiBlock.is(el)
    )
    found.headOption.getOrElse(Preamble)

  def resolveFragment(content: PageContent, fragment: String): Option[markup.Link.ToFragment] =
    val trimmed: String = fragment.trim
    if trimmed.startsWith("^")
    then content.blocks.resolve(id = trimmed.drop(1).trim)
    else if trimmed.contains("#")
    then content.toc.resolveSection(names = trimmed.split('#').map(_.trim).toSeq)
    else content.ids.resolve(trimmed).orElse(content.toc.resolveSection(names = Seq(trimmed)))
