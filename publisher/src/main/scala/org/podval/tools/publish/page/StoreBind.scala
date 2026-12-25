package org.podval.tools.publish.page

import org.podval.tools.publish.markup.{PageErrorKind, StoreFile, StoreListing}
import org.podval.tools.publish.path.{FileName, Path}
import org.podval.tools.publish.site.Pages

private[publish] object StoreBind:
  def run(pages: Pages): Unit =
    var hops: Set[Seq[String]] = Set.empty
    def isAuthoredDirectory(dir: Seq[String]): Boolean =
      pages.get(Path(dir :+ DirectoryPage.fileName).html).exists(_.source.isDefined)
    pages.pages.foreach:
      case page: MarkupPage =>
        page.store.foreach: store =>
          if store.hasMembershipList then
            val children: List[Page] = page.sourcePath.toList.flatMap(sourcePath =>
              bind(store, page, sourcePath, pages.findBySource(_))
            )
            val listed: List[Page] = CollectionIndex.listingChildren(store, children)
            store.setBoundChildren(listed)
            page match
              case directory: DirectoryPage =>
                directory.setStoreChildren(listed)
              case _ =>
            page.sourcePath.foreach: sourcePath =>
              hops = hops ++ selectorHops(
                sourcePath.indexedDirectory,
                StoreListing.members(store.listings).flatMap(_.selector),
                listed.flatMap(_.sourcePath.map(_.path)),
                isAuthoredDirectory
              )
          else store match
            case _: CollectionContent =>
              page match
                case directory: DirectoryPage =>
                  val originals: List[Page] = CollectionIndex.originalsUnder(directory)
                  store.setBoundChildren(originals)
                  directory.setStoreChildren(originals)
                case _ =>
            case _: PlainStore =>
      case _ =>

    // Stack, not a seen-set: a page reached again after the walk returns is a second parent.
    var reportedCycles: Set[Set[Path]] = Set.empty
    def walkStoreCycles(page: Page, stack: List[Page]): Unit =
      val fromRepeat: List[Page] = stack.dropWhile(_ != page)
      if fromRepeat.isEmpty then
        val entered: List[Page] = stack :+ page
        page.store.foreach: store =>
          store.boundChildren.foreach(child => walkStoreCycles(child, entered))
      else
        val chain: List[Page] = fromRepeat :+ page
        val participants: List[Page] = chain.distinct
        val key: Set[Path] = participants.flatMap(_.sourcePath).toSet
        if key.nonEmpty && !reportedCycles.contains(key) then
          val message: String = chain.flatMap(_.sourcePath).map(_.toString).mkString(" -> ")
          if message.nonEmpty then
            reportedCycles = reportedCycles + key
            participants.foreach: participant =>
              participant.sourcePath.foreach: source =>
                pages.site.error(source, PageErrorKind.StoreCycle, message)
    pages.pages.foreach:
      case page: MarkupPage if page.store.exists(_.hasMembershipList) =>
        walkStoreCycles(page, Nil)
      case _ =>

    pages.setSelectorHops(hops)
    pages.removeWhere(pages.isHopPage(_))
    pages.pages.foreach:
      case page: MarkupPage =>
        page.store.filter(_.hasMembershipList).foreach: store =>
          reportUnlisted(store, page, pages.pages)
      case _ =>

  def bind(
    store: StoreContent,
    page: MarkupPage,
    sourcePath: Path,
    findBySource: Path => Option[Page]
  ): List[Page] =
    store.resolvedPaths(sourcePath).zip(StoreListing.members(store.listings)).toList.flatMap: (resolved, member) =>
      findBySource(resolved) match
        case None =>
          page.site.error(sourcePath, PageErrorKind.Unresolved, s"unresolved store include '${member.file.name}'")
          None
        case Some(child) =>
          Some(child)

  def reportUnlisted(store: StoreContent, page: MarkupPage, allPages: Seq[Page]): Unit =
    page.sourcePath.foreach(sourcePath => reportUnlisted(store, page, sourcePath, allPages))

  private def reportUnlisted(store: StoreContent, page: MarkupPage, sourcePath: Path, allPages: Seq[Page]): Unit =
    // Not the indexed directory: `manual/index` does not prefix `manual/about.md`.
    val indexed: Seq[String] = sourcePath.path
    val listed: Set[Path] = store.resolvedPaths(sourcePath).toSet
    allPages.foreach: extra =>
      extra.sourcePath.foreach: extraSource =>
        if isUnlisted(extraSource, sourcePath, indexed, listed) &&
           !mayBeUnlisted(extraSource) then
          page.site.error(
            extraSource,
            PageErrorKind.NotInStore,
            s"not listed in store $sourcePath"
          )

  /** A `+reg` reading is not an include. A translation still has to be named. */
  private[publish] def mayBeUnlisted(sourcePath: Path): Boolean =
    FileName(sourcePath.fileName).reading

  def selectorHops(
    indexed: Seq[String],
    selectors: Seq[StoreFile],
    childSources: Seq[Seq[String]],
    isAuthoredDirectory: Seq[String] => Boolean
  ): Set[Seq[String]] =
    selectors.distinct.flatMap: sel =>
      Path.selectorSegment(Some(sel.name), indexed).flatMap: segment =>
        val hop: Seq[String] = indexed :+ segment
        Option.when(childSources.exists(_.startsWith(hop)) && !isAuthoredDirectory(hop))(hop)
    .toSet

  private def isUnlisted(
    extraSource: Path,
    storeSource: Path,
    indexed: Seq[String],
    listed: Set[Path]
  ): Boolean =
    extraSource != storeSource &&
    extraSource.path.startsWith(indexed) &&
    !listed.contains(extraSource) &&
    !listed.exists(listedSource =>
      extraSource.path.startsWith(listedSource.path) && extraSource.path.length > listedSource.path.length
    )
