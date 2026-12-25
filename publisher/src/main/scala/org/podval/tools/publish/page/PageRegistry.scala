package org.podval.tools.publish.page

import org.podval.tools.publish.path.Path
import scala.collection.mutable.ListBuffer

private[publish] final class PageRegistry:
  private val pagesVar: ListBuffer[Page] = ListBuffer.empty
  private var pagesCache: List[Page] = Nil
  private var pagesCacheValid: Boolean = false

  def pages: List[Page] =
    if !pagesCacheValid then
      pagesCache = pagesVar.toList
      pagesCacheValid = true
    pagesCache

  // First occupant wins, matching `List.find`. `Page.equals` is path identity, so
  // dropping a page uses `eq` and then promotes the earliest page still listed.
  private var byPath: Map[Path, Page] = Map.empty
  private var bySource: Map[Path, Page] = Map.empty
  // Segment lookup ignores extension: alias remainders name a source path, not a published file.
  private var bySourceSegments: Map[Seq[String], Page] = Map.empty
  private var facsimileByDocument: Map[Path, FacsimilePage] = Map.empty

  private[publish] var aliasByPrefix: Map[Seq[String], Alias] = Map.empty

  private var onChange: () => Unit = () => ()

  private[publish] def setOnChange(callback: () => Unit): Unit =
    onChange = callback

  private def changed(): Unit =
    pagesCacheValid = false
    onChange()

  private[publish] def get(path: Path): Option[Page] = byPath.get(path)

  def contains(path: Path): Boolean = byPath.contains(path)

  private def track(page: Page): Unit =
    if !byPath.contains(page.path) then byPath = byPath.updated(page.path, page)
    trackSource(page)
    page match
      case viewer: FacsimilePage =>
        if !facsimileByDocument.contains(viewer.document.path) then
          facsimileByDocument = facsimileByDocument.updated(viewer.document.path, viewer)
      case _ =>

  // Source is often attached after `add` (`claimPage` fills an empty directory).
  private[publish] def trackSource(page: Page): Unit =
    page.sourcePath.foreach: source =>
      if !bySource.contains(source) then bySource = bySource.updated(source, page)
      if !bySourceSegments.contains(source.path) then
        bySourceSegments = bySourceSegments.updated(source.path, page)
    changed()

  private[publish] def removeWhere(drop: Page => Boolean): Unit =
    val removed: List[Page] = pages.filter(drop)
    pagesVar.filterInPlace(!drop(_))
    if removed.nonEmpty then changed()
    removed.foreach(untrack)

  private def untrack(page: Page): Unit =
    if byPath.get(page.path).exists(_ eq page) then
      byPath = pages.find(_.path == page.path) match
        case Some(next) => byPath.updated(page.path, next)
        case None => byPath.removed(page.path)
    page.sourcePath.foreach: source =>
      if bySource.get(source).exists(_ eq page) then
        bySource = pages.find(_.sourcePath.contains(source)) match
          case Some(next) => bySource.updated(source, next)
          case None => bySource.removed(source)
      if bySourceSegments.get(source.path).exists(_ eq page) then
        bySourceSegments = pages.find(_.sourcePath.exists(_.path == source.path)) match
          case Some(next) => bySourceSegments.updated(source.path, next)
          case None => bySourceSegments.removed(source.path)
    page match
      case viewer: FacsimilePage =>
        if facsimileByDocument.get(viewer.document.path).exists(_ eq viewer) then
          facsimileByDocument = pages.collectFirst:
            case next: FacsimilePage if next.document.path == viewer.document.path => next
          match
            case Some(next) => facsimileByDocument.updated(viewer.document.path, next)
            case None => facsimileByDocument.removed(viewer.document.path)
      case _ =>

  private[publish] def add(page: Page): Unit =
    pagesVar += page
    changed()
    track(page)
    page match
      case alias: Alias =>
        aliasByPrefix = aliasByPrefix.updated(alias.path.withoutHtml.path, alias)
      case _ =>
    // Add implied directories
    page.parent
    page.asFullMarkupPage.foreach: page =>
      page.aliases.foreach(add)
      if page.chunk then page.chunks.foreach(add)
      if page.pdf then add(PdfPage(page))
      if page.doc.exists(_.publishesTei) then add(TeiDocumentPage(page))
      if FacsimilePages.needed(page) then add(FacsimilePage(page))

  private[publish] def findBySource(sourcePath: Path): Option[Page] =
    bySource.get(sourcePath)

  private[publish] def findBySourceSegments(segments: Seq[String]): Option[Page] =
    bySourceSegments.get(segments)

  private[publish] def facsimileOf(document: Page): Option[FacsimilePage] =
    facsimileByDocument.get(document.path)
