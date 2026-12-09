package org.podval.tools.publish.page

import org.podval.tools.publish.markup
import org.podval.tools.publish.util.Strings

object AuthoredTransclusion:
  enum Source derives CanEqual:
    case Ok(page: FullMarkupPage, region: Region, content: PageContent)
    case MissingPage
    case UnresolvedFragment
    case NonAuthored

  def apply(link: ResolvedLink, href: String): Source =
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
                markup.Link.resolveFragment(content.blocks, content.toc, content.ids, fragment).flatMap: toFragment =>
                  Region.ofLinkFragment(content, Some(toFragment), requested = true)
                match
                  case None => Source.UnresolvedFragment
                  case Some(region) => Source.Ok(page, region, content)
