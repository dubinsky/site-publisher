package org.podval.tools.publish.page

import org.podval.tools.publish.markup.{PageErrorKind, StoreListing}
import org.podval.tools.publish.site.{Pages, Path}

private[publish] object StoreBind:
  def run(pages: Pages): Unit =
    var hops: Set[Seq[String]] = Set.empty
    def isAuthoredDirectory(dir: Seq[String]): Boolean =
      pages.get(Path(dir :+ DirectoryPage.fileName).html).exists(_.source.isDefined)
    pages.pages.foreach:
      case page: MarkupPage =>
        page.store.foreach: store =>
          if store.hasMembershipList then
            val children: List[Page] = store.bind(page, pages.findBySource(_))
            val listed: List[Page] = CollectionIndex.listingChildren(store, children)
            store.setBoundChildren(listed)
            page match
              case directory: DirectoryPage =>
                directory.setStoreChildren(listed)
              case _ =>
            hops = hops ++ StoreContent.selectorHops(
              page.sourcePath.get.indexedDirectory,
              StoreListing.members(store.listings).flatMap(_.selector),
              listed.flatMap(_.sourcePath.map(_.path)),
              isAuthoredDirectory
            )
          else if store.isCollection then
            page match
              case directory: DirectoryPage =>
                val originals: List[Page] = CollectionIndex.originalsUnder(directory)
                store.setBoundChildren(originals)
                directory.setStoreChildren(originals)
              case _ =>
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
          store.reportUnlisted(page, pages.pages)
      case _ =>
