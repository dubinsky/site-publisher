package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.site.{Messages, Path, Site}
import org.podval.xml.Xml
import org.podval.xml.dsl.{*, given}

/** Collector `Index.Tree` / `Index.Flat` for a root TEI `store`: nested archive tree and
  * a flat list of descendant collections. Generated at render so listing hrefs are not backlinks. */
object StoreIndexes:
  val collectionsSuffix: String = "collections"
  val indexSuffix: String = "index"
  val yearsSuffix: String = "years"

  def isRootStore(page: Page): Boolean =
    page.store.exists(!_.isCollection) &&
      page.sourcePath.exists(_.path.length == 1)

  def pagePath(root: Page, suffix: String): Path =
    Path(Seq(s"${root.sourcePath.get.fileName}-$suffix")).html

  def pageTitle(root: Page, kind: StoreIndexPage.Kind): String =
    given Language.Spec = root.site.languageSpec
    kind match
      case StoreIndexPage.Kind.Tree =>
        Messages.text("tree.title")
      case StoreIndexPage.Kind.Flat =>
        Messages.text("index.title")

  def tree(root: Page): Xml.Element =
    treeIndex(root, Nil)

  def flat(root: Page): Xml.Element =
    ul(collectionsUnder(root).map(flatItem(root, _)))

  private def treeIndex(storePage: Page, stack: List[Page]): Xml.Element =
    val selectorLabel: String =
      StoreTree.by(storePage).map(_.selector).map(PageHeader.selectorDisplayName(_, storePage.site.languageSpec))
        .getOrElse("")
    val entered: List[Page] = storePage :: stack
    val items: Seq[Xml.Element] = StoreTree.childPages(storePage).map(child => treeItem(child, entered))
    div(className := "tree-index",
      ul(
        li(em(selectorLabel)),
        li(ul(items))
      )
    )

  private def treeItem(page: Page, stack: List[Page]): Xml.Element =
    val nested: Seq[Xml.Element] =
      if stack.contains(page) then Seq.empty
      else if page.store.exists(!_.isCollection) && StoreTree.childPages(page).nonEmpty then
        Seq(treeIndex(page, stack))
      else Seq.empty
    li(treeLink(page), nested)

  private def treeLink(page: Page): Xml.Element =
    NamedWindows.setXmlTarget(
      a(href := page.publishedPath.toString, treeLabel(page)),
      page
    )

  private def treeLabel(page: Page): String =
    page.storeName.map(_.label).getOrElse(page.listTitle)

  private def flatItem(root: Page, collection: Page): Xml.Element =
    val header: String = pathHeaderHorizontal(collection, root)
    val title: String =
      collection.store.flatMap(_.title).map(_.getText.trim).filter(_.nonEmpty)
        .getOrElse(collection.listTitle)
    val label: String = if header.isEmpty then title else s"$header: $title"
    val link: Xml.Element =
      NamedWindows.setXmlTarget(
        a(href := collection.publishedPath.toString, label),
        collection
      )
    // Collector always emits `<abstract>`, even empty; tei.css `margin-top/bottom: 1em` is the
    // blank line between items on `/`.
    val description: Xml.Element = collection.store.flatMap(_.description).fold(Xml.element("abstract")): xml =>
      PageHeader.resolvedFragment(collection, xml)
    li(link, description)

  def pathHeaderHorizontal(page: Page, root: Page): String =
    PageHeader.joinCrumbs(storeChain(page).dropWhile(_.path == root.path))

  /** Collection path for a backlink group. Drops a root-store prefix when one is an ancestor. */
  def collectionHeader(collection: Page): String =
    val chain: Seq[Page] = storeChain(collection)
    val dropped: Seq[Page] =
      chain.find(isRootStore).fold(chain)(root => chain.dropWhile(_.path == root.path))
    PageHeader.joinCrumbs(dropped)

  /** Store path, then the document's file stem, in the breadcrumb spelling. */
  def documentPath(page: Page, root: Page): String =
    PageHeader.appendArchivePath(pathHeaderHorizontal(page, root), CollectionIndex.baseName(page))

  def collectionOf(page: Page): Option[Page] =
    (page.storeAncestors :+ page).findLast(_.store.exists(_.isCollection))

  private def storeChain(page: Page): Seq[Page] = page.storeChain

  def documentsUnder(root: Page, pages: Seq[Page]): Seq[Page] =
    pages.filter: page =>
      page.isInstanceOf[FullMarkupPage] &&
        page.doc.exists(_.publishesTei) &&
        !CollectionIndex.isTranslation(page) &&
        !CollectionIndex.isReading(page) &&
        page.storeAncestors.exists(_.path == root.path)

  def collectionsUnder(root: Page): Seq[Page] =
    def walk(page: Page, stack: List[Page]): Seq[Page] =
      if stack.contains(page) then Nil
      else page.store match
        case Some(store) if store.isCollection => Seq(page)
        case Some(_) =>
          val entered: List[Page] = page :: stack
          StoreTree.childPages(page).flatMap(child => walk(child, entered))
        case None => Seq.empty
    walk(root, Nil)

  /** One root keeps that root's tree order. Any other count is the published path. */
  def orderCollections(site: Site, collections: Seq[Page]): Seq[Page] =
    site.pages.pages.filter(isRootStore) match
      case Seq(root) =>
        val under: Seq[Page] = collectionsUnder(root).filter(collections.contains)
        val rest: Seq[Page] = collections.filterNot(under.contains).sortBy(_.publishedPath.toString)
        under ++ rest
      case _ =>
        collections.sortBy(_.publishedPath.toString)

  def collectionGroup(collection: Page, body: Xml.Nodes): Xml.Element =
    li(
      className := "backlinks-collection",
      a(
        className := "page-ref",
        href := collection.publishedPath.toString,
        NamedWindows.targetAttr(collection).map(name => target := name),
        collectionHeader(collection)
      ),
      body
    )

  def groupedCollectionItems[A](
    site: Site,
    items: Seq[A]
  )(
    collectionOf: A => Option[Page],
    titleOf: A => String,
    render: A => Xml.Element
  ): Seq[Xml.Element] =
    val grouped: Map[Option[Page], Seq[A]] = items.groupBy(collectionOf)
    val ordered: Seq[Page] = orderCollections(site, grouped.keys.flatten.toSeq)
    val groups: Seq[Xml.Element] = ordered.flatMap: collection =>
      grouped.get(Some(collection)).map: members =>
        collectionGroup(collection, Seq(ul(members.sortBy(titleOf).map(render))))
    val rest: Seq[Xml.Element] =
      grouped.get(None).toSeq.flatMap(members => members.sortBy(titleOf).map(render))
    groups ++ rest
