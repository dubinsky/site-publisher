package org.podval.tools.publish.markup

import org.podval.tools.publish.page.{AuthoredContent, ChunkedMarkupPage, FullMarkupPage, Page, PageContent}
import org.podval.tools.publish.util.{Files, Strings}
import org.podval.xml.{CssClass, Xml}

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
    fragment: Option[Link.ToFragment],
    requested: Boolean
  ): Option[Region] =
    fragment match
      case None => Option.when(!requested)(Whole)
      case Some(section: Link.ToSection) => Some(Section(section.id))
      case Some(block: Link.ToBlock) => Some(Block(block.id))
      case Some(toId: Link.ToId) =>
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

  def resolveFragment(content: PageContent, fragment: String): Option[Link.ToFragment] =
    val trimmed: String = fragment.trim
    if trimmed.startsWith("^")
    then content.blocks.resolve(id = trimmed.drop(1).trim)
    else if trimmed.contains("#")
    then content.toc.resolveSection(names = trimmed.split('#').map(_.trim).toSeq)
    else content.ids.resolve(trimmed).orElse(content.toc.resolveSection(names = Seq(trimmed)))

object Transclusion:
  object ChromeClass extends CssClass("transclusion")
  object HeaderClass extends CssClass("transclusion-header")
  object SourceClass extends CssClass("transclusion-source")
  object ContentClass extends CssClass("transclusion-content")
  object UnresolvedClass extends CssClass("unresolved-transclusion")
  object LoopClass extends CssClass("transclusion-loop")

  def isChrome(element: Xml.Element): Boolean = element.has(ChromeClass)

  enum Source derives CanEqual:
    case Ok(page: FullMarkupPage, region: Region, content: PageContent)
    case MissingPage
    case UnresolvedFragment
    case NonAuthored

  def authoredSource(link: Link, href: String): Source =
    val requested: Option[String] = Strings.splitFirst(href, '#')._2.map(_.trim).filter(_.nonEmpty)
    val page0: Page = link.page.real
    val owner: Option[(FullMarkupPage, Region)] = page0 match
      case chunk: ChunkedMarkupPage =>
        val default: Region = chunk.sectionId.map(Region.Section(_)).getOrElse(Region.Whole)
        Some((chunk.markupPage, default))
      case full: FullMarkupPage =>
        full.doc match
          case Some(_: AuthoredContent) => Some((full, Region.Whole))
          case _ => None
      case _ =>
        None
    owner match
      case None => Source.NonAuthored
      case Some((page, default)) =>
        page.content match
          case None => Source.NonAuthored
          case Some(content) =>
            requested match
              case None => Source.Ok(page, default, content)
              case Some(fragment) =>
                Region.resolveFragment(content, fragment).flatMap: toFragment =>
                  Region.ofLinkFragment(content, Some(toFragment), requested = true)
                match
                  case None => Source.UnresolvedFragment
                  case Some(region) => Source.Ok(page, region, content)

  // Obsidian Bases files are queries (`![[Books.base]]`, `![[Books.base#Favorites]]`).
  // The category member list replaces them. Drop the embed and do not report it.
  private[publish] def isObsidianBase(href: String): Boolean =
    val (path: String, _) = Strings.splitFirst(href.trim, '#')
    val name: String = path.split('/').map(_.trim).filterNot(_.isEmpty).lastOption.getOrElse(path.trim)
    Files.nameAndExtension(name)._2.exists(_.equalsIgnoreCase("base"))
