package org.podval.tools.publish.page

import org.podval.tools.publish.site.Path

private[publish] final class PageRegistry:
  private var pagesVar: List[Page] = List.empty

  def pages: List[Page] = pagesVar

  // First occupant wins, matching `List.find`. `Page.equals` is path identity, so
  // dropping a page uses `eq` and then promotes the earliest page still listed.
  private var byPath: Map[Path, Page] = Map.empty
  private var bySource: Map[Path, Page] = Map.empty

  private[publish] var aliasByPrefix: Map[Seq[String], Alias] = Map.empty

  private[publish] def get(path: Path): Option[Page] = byPath.get(path)

  def contains(path: Path): Boolean = byPath.contains(path)

  private def track(page: Page): Unit =
    if !byPath.contains(page.path) then byPath = byPath.updated(page.path, page)
    trackSource(page)

  // Source is often attached after `add` (`claimPage` fills an empty directory).
  private[publish] def trackSource(page: Page): Unit =
    page.sourcePath.foreach: source =>
      if !bySource.contains(source) then bySource = bySource.updated(source, page)

  private[publish] def removeWhere(drop: Page => Boolean): Unit =
    val removed: List[Page] = pagesVar.filter(drop)
    pagesVar = pagesVar.filterNot(drop)
    removed.foreach(untrack)

  private def untrack(page: Page): Unit =
    if byPath.get(page.path).exists(_ eq page) then
      byPath = pagesVar.find(_.path == page.path) match
        case Some(next) => byPath.updated(page.path, next)
        case None => byPath.removed(page.path)
    page.sourcePath.foreach: source =>
      if bySource.get(source).exists(_ eq page) then
        bySource = pagesVar.find(_.sourcePath.contains(source)) match
          case Some(next) => bySource.updated(source, next)
          case None => bySource.removed(source)

  private[publish] def add(page: Page): Unit =
    pagesVar = pagesVar.appended(page)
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
