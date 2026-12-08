package org.podval.tools.publish.page

import org.podval.metadata.{Language, Term}
import org.podval.tools.publish.markup.PlainText

/** Archive-path text: crumbs, display names, and the citation address.
  * The document-header table stays on `PageHeader`. */
object ArchivePath:
  private[page] val join: String = " / "

  /** Drop the ancestor that is the site's only root store. A second root puts the crumb back. */
  private[page] def visibleAncestors(page: Page): Seq[Page] =
    val ancestors: Seq[Page] = StoreTree.ancestors(page)
    page.site.pages.pages.filter(StoreIndexes.isRootStore) match
      case Seq(root) => ancestors.filterNot(_.path == root.path)
      case _ => ancestors

  /** Same words as a breadcrumb step, joined the way the bar separates steps. */
  private[page] def joinCrumbs(pages: Seq[Page]): String =
    pages.map(crumbLabel).filter(_.nonEmpty).mkString(join)

  private[page] def crumbLabel(page: Page): String =
    val spec: Language.Spec = page.site.languageSpec
    val raw: String = page.names.doFind(spec).name
    val short: String = pageDisplayName(page)
    val selectorId: Option[String] = selectorName(page)
    val selectorWord: Option[String] = selectorId.map(id => page.site.terms.word(id)(using spec))
    val redundant: Boolean = selectorId.exists: id =>
      val term: Term = page.site.terms.getById(id)
      term.names.hasName(raw) || term.plural(spec).contains(raw)
    val parts: Seq[String] = selectorWord.toSeq ++ Option.unless(redundant)(short).toSeq
    if parts.nonEmpty then parts.mkString(" ") else short

  /** `by/@selector` of the parent store, `"document"` only when that collection omitted its axis,
    * or a parent directory segment that is a known selector (`archive/` → archive/архив). */
  private[page] def selectorName(page: Page): Option[String] =
    // A catalog directory named `name` is not the list's selector.
    if page.isInstanceOf[EntityListPage] then None
    else page.parent.flatMap: parent =>
      val parentIndex: Option[StoreContent] = parent.store
      StoreTree.by(parent).map(_.selector.id)
        .orElse:
          Option.when(
            parentIndex.exists(store =>
              store.isCollection && store.index.selector.isEmpty && store.axis.resolved.isEmpty
            )
          )("document")
        .orElse:
          val segment: String =
            if parent.isDirectory && parent.path.path.length > 1
            then parent.path.path.init.last
            else parent.path.fileName
          parent.site.terms.forName(segment).map(_.id)

  private[page] def pageDisplayName(page: Page): String =
    StoreTree.storeName(page).map(_.lexicon).getOrElse:
      page match
        case _: EntityListPage => page.title
        case _ => page.titleFromPath

  /** Ancestors `addressLabel` would use, plus this collection. Not for documents. */
  private[page] def collectionAddress(page: Page): String =
    joinCrumbs(visibleAncestors(page) :+ page)

  private[page] def collectionVisibleTitle(page: Page): Option[String] =
    page.store.flatMap(_.title).map(title =>
      PlainText.visible(title, skipNotes = true, skipTips = true).trim
    ).filter(_.nonEmpty)

  /** Store crumbs, with the single root store omitted, then this document. */
  private[page] def addressLabel(page: Page): String =
    val self: Seq[Page] = if page.store.isEmpty then Seq(page) else Seq.empty
    joinCrumbs(visibleAncestors(page) ++ self)
