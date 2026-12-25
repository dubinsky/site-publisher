package org.podval.tools.publish.page

import org.podval.tools.publish.js
import org.podval.tools.publish.markup.{HtmlMarkup, Section, Toc}
import org.podval.tools.publish.util.Icon
import org.podval.xml.Xml
import scala.annotation.tailrec
import java.util.Locale

// Note: TOC - no sectionId, isTerminal = false
final class ChunkedMarkupPage(
  val markupPage: FullMarkupPage,
  val sectionId: Option[String],
  isTerminal: Boolean,
  name: String
) extends MarkupPage(
  markupPage.site,
  markupPage.path.add(name).html
):
  override def participation: PageParticipation = PageParticipation.Listed

  override def markupContent: Option[Xml.Element] = markupPage.markupContent(
    sectionId = sectionId,
    isTerminal = isTerminal
  )

  // Chunks live under /P/; do not synthesize a DirectoryPage at /P/index.html
  // (that path is the TOC chunk). Same parent as the unchunked document.
  override lazy val parent: Option[DirectoryPage] = markupPage.parent

  override def titleFromPath: String =
    if sectionId.isEmpty then markupPage.titleFromPath else path.fileName

  override def titleDefault: String =
    if sectionId.isEmpty then markupPage.title else path.fileName

  override protected def iconDefault: Icon = Icon.note

  override def pageHeader: Option[Xml.Element] =
    Option.when(markupPage.source.isDefined)(PageHeader.of(markupPage, rendered = this))

  override protected def extraLibraries: List[js.JSLibrary] =
    Option.when(PageHeader.showsCitation(this))(js.CitationCopy).toList

  override protected def proseOwner: MarkupPage = markupPage

  override protected def formatSourcePage: Option[FullMarkupPage] = Some(markupPage)
  override protected def formatIsChunked: Boolean = true

  override def up: Option[Page] = sectionId match
    case None => super.up
    case Some(id) =>
      val parentSection: Option[Section] =
        markupPage.content.map(_.toc.getSection(id)).flatMap(_.parent)
      parentSection.flatMap(section => markupPage.chunks.find(_.sectionId.contains(section.id)))
        .orElse(markupPage.chunks.find(_.sectionId.isEmpty))

  override def prev: Option[Page] =
    val all: Seq[ChunkedMarkupPage] = markupPage.chunks
    val i: Int = all.indexWhere(_.path == path)
    Option.when(i > 0)(all(i - 1))

  override def next: Option[Page] =
    val all: Seq[ChunkedMarkupPage] = markupPage.chunks
    val i: Int = all.indexWhere(_.path == path)
    Option.when(i >= 0 && i < all.length - 1)(all(i + 1))

object ChunkedMarkupPage:
  def chunks(toc: Toc, page: FullMarkupPage): Seq[ChunkedMarkupPage] =
    val stems: Map[String, String] = fileStems(toc, page.chunkDepth)
    val root: ChunkedMarkupPage = ChunkedMarkupPage(
      page,
      sectionId = None,
      isTerminal = false,
      name = DirectoryPage.fileName
    )
    val rest: Seq[ChunkedMarkupPage] =
      for section <- chunkSections(toc, page.chunkDepth)
      yield ChunkedMarkupPage(
        page,
        sectionId = Some(section.id),
        isTerminal = section.depth == page.chunkDepth - 1,
        name = stems(section.id)
      )
    root +: rest

  def chunkName(toc: Toc, sectionId: String, chunkDepth: Option[Int]): String = chunkDepth match
    case None => ""
    case Some(chunkDepth) => chunkName(toc, Some(sectionId), chunkDepth)

  def chunkName(toc: Toc, sectionId: Option[String], chunkDepth: Int): String = sectionId match
    case None =>
      s"${DirectoryPage.fileName}.${HtmlMarkup.extension}"
    case Some(sectionId) =>
      val section: Section = chunkAncestor(toc.getSection(sectionId), chunkDepth)
      s"${fileStems(toc, chunkDepth)(section.id)}.${HtmlMarkup.extension}"

  @tailrec
  private def chunkAncestor(section: Section, chunkDepth: Int): Section =
    if section.depth <= chunkDepth - 1 then section
    else section.parent match
      case Some(parent) => chunkAncestor(parent, chunkDepth)
      case None => section

  private def chunkSections(toc: Toc, chunkDepth: Int): Seq[Section] =
    toc.flatten.filter(section => section.depth == chunkDepth - 2 || section.depth == chunkDepth - 1)

  // `index` is the TOC chunk. A section id that matches it, ignoring case, gets a suffixed file stem.
  private def fileStems(toc: Toc, chunkDepth: Int): Map[String, String] =
    chunkSections(toc, chunkDepth).foldLeft((Set(DirectoryPage.fileName.toLowerCase(Locale.ROOT)), Map.empty[String, String])):
      case ((used, stems), section) =>
        val stem: String = unusedIgnoreCase(section.id, used)
        (used + stem.toLowerCase(Locale.ROOT), stems + (section.id -> stem))
    ._2

  private def unusedIgnoreCase(base: String, used: Set[String]): String =
    if !used.contains(base.toLowerCase(Locale.ROOT)) then base
    else Iterator.from(2).map(n => s"$base-$n").dropWhile(name => used.contains(name.toLowerCase(Locale.ROOT))).next()

