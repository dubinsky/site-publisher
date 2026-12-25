package org.podval.tools.publish.page

import org.podval.tools.publish.js
import org.podval.tools.publish.markup.{FrontMatter, HtmlMarkup, PageErrorKind}
import org.podval.tools.publish.path.Path
import org.podval.tools.publish.site.Site
import org.podval.xml.Xml

abstract class FullMarkupPage(site: Site, path: Path) extends MarkupPage(site, path):
  override def participation: PageParticipation = PageParticipation.Listed

  final override def prev: Option[Page] = parent.flatMap(_.prev(this))
  override def next: Option[Page] = parent.flatMap(_.next(this))

  final override def markupContent: Option[Xml.Element] =
    markupContent(sectionId = None, isTerminal = true)
  final override def pageHeader: Option[Xml.Element] = Option.when(source.isDefined)(PageHeader.of(this))
  final def chunks: Seq[ChunkedMarkupPage] =
    content.map(pageContent => ChunkedMarkupPage.chunks(pageContent.toc, this)).getOrElse(Seq.empty)
  override protected def formatSourcePage: Option[FullMarkupPage] = Some(this)

  override protected def facsimileAside: Option[Xml.Element] =
    if FacsimilePages.needed(this) then FacsimilePages.aside(this) else None

  override protected def extraLibraries: List[js.JSLibrary] =
    Option.when(FacsimilePages.needed(this))(js.FacsimileAside).toList ++
      Option.when(PageHeader.showsCitation(this))(js.CitationCopy).toList

  final def aliases: Seq[Alias] =
    postAlias.toSeq ++
      frontMatter.aliasHrefs.map(alias => Alias.fromHref(site, this, alias)) ++
      frontMatter.permalink.toSeq.map(alias => new Alias(site, this, alias.withExtension(HtmlMarkup.extension)))

  private def postAlias: Option[Alias] = frontMatter.posting match
    case FrontMatter.Post.No => None
    case FrontMatter.Post.Yes(postTitle) =>
      date match
        case None =>
          site.error(path, PageErrorKind.NoDate, s"No date for an automatic blog post")
          None
        case Some(found) =>
          val title: String = postTitle.getOrElse(path.fileName)
          val alias: Alias = Alias(site, this, Posts.path(found.localDate, title).html.withoutHtml.toString)
          alias.rememberPostDate(found.localDate)
          Some(alias)

  final def tocDepth: Int = frontMatter.tocDepth.getOrElse(FullMarkupPage.defaultTocDepth)
  final def hasToc: Boolean = chunk || frontMatter.tocDepth.isDefined
  final def chunk: Boolean = frontMatter.chunk
  final def chunkDepth: Int = frontMatter.chunkDepth
  final def pdf: Boolean = frontMatter.pdf

object FullMarkupPage:
  val defaultTocDepth: Int = 2
  val defaultChunkDepth: Int = 2
