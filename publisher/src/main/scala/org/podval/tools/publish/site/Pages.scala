package org.podval.tools.publish.site

import org.podval.metadata.Names
import org.podval.store.{Store, Stores}
import org.podval.tools.publish.markup.{EntityKind, EntityListSpec, PageErrorKind, PageErrorReporter}
import org.podval.tools.publish.page.{Alias, Alternates, CollectionIndex, DirectoryPage,
  EmbeddedAsset, EntityListPage, EntityLists, EntityListsContent, FacsimilePage, FacsimilePages, Feed, FrontMatter,
  GraphJson, GraphPage, Link, MapPage, MarkupPage, MentionsJson, Page, PageParticipation,
  PageRegistry, PageResolver, PageScanner, PageSource, PlaceMap, Robots,
  SearchJson, SearchPage, Sitemap, StoreBind, StoreIndexPage, StoreIndexes, StoreTree,
  YearIndexPage}
import org.podval.tools.publish.util.Files
import org.podval.xml.Xml
import java.io.File

final class Pages(private[publish] val site: Site):
  private val registry: PageRegistry = new PageRegistry
  private var siteStoreVar: Option[Stores[Store]] = None
  private lazy val resolver: PageResolver = new PageResolver(site, registry, this, () => siteStoreVar)
  private lazy val scanner: PageScanner = new PageScanner(site, registry, this)

  def pages: List[Page] = registry.pages

  def contains(path: Path): Boolean = registry.contains(path)

  private[publish] def get(path: Path): Option[Page] = registry.get(path)

  private def add(page: Page): Unit = registry.add(page)

  private[publish] def removeWhere(drop: Page => Boolean): Unit = registry.removeWhere(drop)

  private[publish] def findBySource(sourcePath: Path): Option[Page] = registry.findBySource(sourcePath)

  private def aliasByPrefix: Map[Seq[String], Alias] = registry.aliasByPrefix

  private def aliasByPrefix_=(updated: Map[Seq[String], Alias]): Unit =
    registry.aliasByPrefix = updated

  private def resolveStores(): Unit = StoreBind.run(this)

  def find(
    path: Path,
    mode: PathMatch,
    kind: Option[EntityKind]
  ): Option[Page] = resolver.find(path, mode, kind)

  private[site] def findViaAlias(path: Path): Option[Page] = resolver.findViaAlias(path)

  def rewriteRequest(request: Path): Option[Path] = resolver.rewriteRequest(request)

  def resolve(
    ref: String,
    kind: Option[EntityKind],
    from: Page
  ): Option[Link] = resolver.resolve(ref, kind, from)

  def resolveAsset(
    element: Xml.Element,
    from: Page,
    errorReporter: PageErrorReporter,
    reportMissing: Boolean
  ): Xml.Element = resolver.resolveAsset(element, from, errorReporter, reportMissing)

  private var alternatesVar: Alternates.Index = Alternates.Index.empty

  def alternates: Alternates.Index = alternatesVar

  // First JSON or head render. `load` has already built alternates, so a translation cluster exists.
  private lazy val mentionsVar: MentionsJson.Harvest = MentionsJson.harvest(site)

  private[publish] def mentions: MentionsJson.Harvest = mentionsVar

  // Header pages
  private var headerPagesVar: List[Page] = List.empty
  def headerPages: List[Page] = headerPagesVar

  private var configuredHomeVar: Option[Page] = None
  private[publish] def configuredHome: Option[Page] = configuredHomeVar

  def facsimilePage(page: Page): Option[FacsimilePage] =
    val original: Page = FacsimilePages.original(page)
    pages.collectFirst:
      case viewer: FacsimilePage if viewer.document.path == original.path => viewer

  def load(): Unit =
    // Add embedded assets
    EmbeddedAsset.embeddedAssets(site).foreach(add)

    // Add automatic pages
    val automaticPages: Seq[Page] = Seq(
      site.errors,
      site.tags,
      site.posts
    )
    automaticPages.foreach(add)
    if site.config.graph.enabled then
      add(GraphPage(site))
      add(GraphJson(site))
    if site.config.search.enabled then
      add(SearchPage(site))
      add(SearchJson(site))

    // Scan the directories and add all source pages
    scanner.scan(Seq.empty, site.sourceDirectory, None, None)

    // Post listing batches after scan so `Posts.posts` is complete.
    site.posts.paged.foreach(add)

    // Add synthetic assets that were not supplied explicitly
    if get(Sitemap.path).isEmpty then add(Sitemap(site))
    if get(Robots.path).isEmpty then add(Robots(site))
    if get(Feed.path).isEmpty then add(Feed(site))

    resolveStores()
    addStoreIndexes()
    addMapPage()
    installSearchAlias()
    installHome()
    headerPagesVar = resolveHeaderPages()

    // Report conflicting pages
    pages
      .groupBy(_.path)
      .filter(_._2.length > 1)
      .toList
      .foreach((path: Path, pages: List[Page]) => site.error(
        path,
        PageErrorKind.Duplicate,
        s"Duplicates for the path $path: ${pages.map(_.title).tail.mkString(", ")}"
      ))

    resolver.indexEntities()
    resolveEntityLists()
    // After entity-list pages exist. Earlier `resolveOption` reads must not stick.
    pages.foreach(page => StoreTree.node(page).freeze())
    siteStoreVar = Some(StoreTree.siteStore(pages, Names(site.config.title)))
    installCollectionAliases()
    alternatesVar = Alternates.build(site)
    CollectionIndex.reportReadings(site)

    site.errors.throwIfErrors()

  private def installHome(): Unit =
    site.config.home.map(_.trim).filter(_.nonEmpty).foreach: home =>
      val requested: Path = Path.fromHref(home)
      val target: Option[Page] = pageForSpec(home)
      target match
        case None =>
          site.error(requested, PageErrorKind.Unresolved, s"home page not found: $home")
        case Some(target) =>
          configuredHomeVar = Some(target)
          val index: Path = Path(DirectoryPage.fileName).html
          get(index) match
            case Some(page) if page.sourcePath.isDefined =>
              site.error(
                index,
                PageErrorKind.Duplicate,
                s"home: '$home' cannot coexist with an authored index"
              )
            case Some(_: DirectoryPage) =>
              removeWhere(page => page.path == index && page.isInstanceOf[DirectoryPage])
              add(new Alias(site, target, index))
            case None =>
              add(new Alias(site, target, index))
            case Some(_) =>
              site.error(
                index,
                PageErrorKind.Duplicate,
                s"home: '$home' cannot occupy $index"
              )

  private def resolveHeaderPages(): List[Page] =
    site.config.headerPages.foldLeft(List.empty[Page]): (acc, spec) =>
      val trimmed: String = spec.trim
      if trimmed.isEmpty then acc
      else
        pageForSpec(trimmed) match
          case None =>
            site.error(Path.fromHref(trimmed), PageErrorKind.Unresolved, s"header page not found: $trimmed")
            acc
          case Some(page) =>
            if acc.exists(_.path == page.path) then acc
            else acc :+ page

  private[publish] def pageForSpec(spec: String): Option[Page] =
    val requested: Path = Path.fromHref(spec.trim)
    find(requested, PathMatch.Full, kind = None)
      .orElse(Option.when(requested.extension.isEmpty)(find(requested.html, PathMatch.Full, kind = None)).flatten)

  private def installCollectionAliases(): Unit =
    StoreTree.aliasPages(siteStore).foreach: (name, target) =>
      installPrefixAlias(name, target, "collection alias")
    pages.foreach: page =>
      if page.doc.exists(_.asEntityLists.isDefined) then
        val segs: Seq[String] = EntityLists.prefix(page)
        if segs.nonEmpty then installPrefixAlias(segs.mkString("/"), page, "entity lists")

  def siteStore: Stores[Store] = siteStoreVar.getOrElse:
    throw IllegalStateException("site store is not attached")

  /** Worker table rows: a directory, store, entity-list, or leaf index. A leaf `to` is absent. */
  def collectionAliasEntries: Seq[CollectionAliases.Entry] =
    aliasByPrefix.toSeq.flatMap: (from, alias) =>
      val real: Page = alias.real
      resolver.aliasDirectory(real) match
        case Some(directory) =>
          Some(CollectionAliases.Entry(from, Some(directory), real.path))
        case None if real.leafIndex =>
          Some(CollectionAliases.Entry(from, None, real.path))
        case None =>
          None

  /** Public href. Alias prefixes stay inbound (`findViaAlias`, the worker table).
    * They are not substituted into emitted hrefs. */
  def publishedPath(page: Page): Path = publishedPath(page.real.path)

  def publishedPath(path: Path): Path = path

  private var selectorHopsVar: Set[Seq[String]] = Set.empty

  def isSelectorHop(directory: Seq[String]): Boolean = selectorHopsVar.contains(directory)

  private[publish] def setSelectorHops(hops: Set[Seq[String]]): Unit =
    selectorHopsVar = hops

  private[publish] def isHopPage(page: Page): Boolean =
    page.isDirectory && page.source.isEmpty && selectorHopsVar.contains(page.path.path.init)

  // Note: only (implied) directories are added without sourcePath
  private[publish] def claim(path: Path, sourcePath: Path): Option[(Page, Boolean)] =
    get(path.html) match
      case Some(directory: DirectoryPage) =>
        Some((directory, false))
      case Some(existing) =>
        site.error(
          sourcePath,
          PageErrorKind.Duplicate,
          s"$sourcePath collides with ${existing.path}"
        )
        None
      case None =>
        Some((DirectoryPage(site, path.html), true))

  def getOrAddDirectory(path: Path, sourcePath: Path): Option[DirectoryPage] =
    require(path.fileName == Path.indexSegment)
    claim(path, sourcePath).flatMap: (page, addIt) =>
      page match
        case directory: DirectoryPage =>
          if addIt then add(directory)
          Some(directory)
        case _ =>
          None

  private def addStoreIndexes(): Unit =
    val roots: Seq[Page] = pages.filter(StoreIndexes.isRootStore)
    roots.foreach: root =>
      addIndex(StoreIndexPage.tree(site, root))
      addIndex(StoreIndexPage.flat(site, root))
      val docs = StoreIndexes.documentsUnder(root, pages)
      if docs.nonEmpty then addIndex(YearIndexPage(site, root, docs))

  private def addIndex(page: MarkupPage): Unit =
    if absorbAtPath(page) then add(page)

  // After the scan, before aliases. `located` is the emit check; case counts wait until write.
  private def addMapPage(): Unit =
    val located: Seq[Page] = PlaceMap.located(pages)
    if located.nonEmpty then
      val places: Seq[Page] = pages.filter(_.entityKind.contains(EntityKind.Place))
      val page: MapPage = MapPage(site, places)
      if absorbAtPath(page) then
        add(page)
        if page.participation.leafAlias then installLeafAlias("map", page)

  private def absorbAtPath(page: MarkupPage): Boolean =
    page.participation.absorption match
      case PageParticipation.Absorption.None =>
        true
      case PageParticipation.Absorption.AnyMarkup =>
        // The scan already created a page for `{root}-collections`, `{root}-index`, or `{root}-years`.
        // That file is the text above the list.
        get(page.path) match
          case Some(existing: MarkupPage) =>
            existing.source.foreach: source =>
              page.setSource(PageSource(
                page = page,
                markup = source.markup,
                sourcePath = source.sourcePath,
                frontMatterStandAlone = source.frontMatterStandAlone
              ))
            removeWhere(_ eq existing)
          case _ =>
            ()
        true
      case PageParticipation.Absorption.MarkupProse =>
        // Markup at this path is prose above the generated page. An entity file stays, and the page is not added.
        get(page.path) match
          case None =>
            true
          case Some(existing: MarkupPage) if isMarkupProse(existing) =>
            existing.source.foreach: source =>
              page.setSource(proseSource(page, source))
            removeWhere(_ eq existing)
            true
          case Some(existing) =>
            val what: String = page match
              case _: MapPage => "map"
              case list: EntityListPage => s"entity list '${list.spec.id}'"
              case _ => page.path.toString
            site.error(
              existing.sourcePath.getOrElse(page.path),
              PageErrorKind.Duplicate,
              s"$what collides with $existing"
            )
            false

  private def isMarkupProse(page: MarkupPage): Boolean =
    page.doc.exists(_.isMarkupProse)

  private def proseSource(page: MarkupPage, source: PageSource): PageSource =
    PageSource(
      page = page,
      markup = source.markup,
      sourcePath = source.sourcePath,
      frontMatterStandAlone = source.frontMatterStandAlone,
      recordParseErrors = false
    )

  private def installSearchAlias(): Unit =
    if site.config.search.enabled then
      get(Path("search").html).foreach: page =>
        if page.participation.leafAlias then installLeafAlias("search", page)

  private def installLeafAlias(name: String, target: Page): Unit =
    installPrefixAlias(name, target, "store index alias")

  private def installPrefixAlias(name: String, target: Page, what: String): Unit =
    val source: Path = target.sourcePath.getOrElse(target.path)
    val short: Path = Path.fromHref(name)
    val key: Seq[String] = short.path
    if key.isEmpty then
      site.error(source, PageErrorKind.Unresolved, s"$what is empty")
    else
      aliasByPrefix.get(key) match
        case Some(existing) if existing.real == target.real =>
          ()
        case Some(existing) =>
          site.error(
            source,
            PageErrorKind.Duplicate,
            s"$what '$name' collides with $existing"
          )
        case None =>
          get(short.html) match
            case Some(other) if other.real == target.real =>
              aliasByPrefix = aliasByPrefix.updated(key, other match
                case alias: Alias => alias
                case _ => new Alias(site, target.real, short.html)
              )
            case Some(other) =>
              site.error(
                source,
                PageErrorKind.Duplicate,
                s"$what '$name' collides with $other"
              )
            case None =>
              aliasByPrefix = aliasByPrefix.updated(key, new Alias(site, target.real, short.html))

  private def resolveEntityLists(): Unit =
    pages.foreach: page =>
      page.doc.flatMap(_.asEntityLists).foreach: lists =>
        absorbInlineList(page, lists)
        val built: List[EntityListPage] = EntityLists.listPages(page, lists.index, get)
        val keptPages: List[EntityListPage] = built.filter(absorbAtPath)
        keptPages.foreach(add)
        keptPages.foreach(_.setSiblings(keptPages))
        addMentionsFiles(page, lists.index)

  private def addMentionsFiles(catalog: Page, index: EntityListSpec.Decoded): Unit =
    EntityLists.kept(index, pages).foreach: (spec, members) =>
      if spec.kind == EntityKind.Person then
        val jsonPath: Path = EntityLists.listPath(catalog, spec).withExtension("json")
        get(jsonPath) match
          case Some(existing) =>
            site.error(
              catalog.sourcePath.getOrElse(jsonPath),
              PageErrorKind.Duplicate,
              s"mentions file '${spec.id}' collides with $existing"
            )
          case None =>
            add(MentionsJson(site, jsonPath, catalog, spec, members))

  private def absorbInlineList(catalog: Page, lists: EntityListsContent): Unit =
    catalog match
      case markup: MarkupPage =>
        EntityLists.kept(lists.index, pages) match
          case Seq((spec, _)) =>
            val path: Path = EntityLists.listPath(catalog, spec)
            get(path) match
              case Some(existing: MarkupPage) if isMarkupProse(existing) =>
                existing.source.foreach: source =>
                  markup.setInlineListProse(proseSource(markup, source))
                removeWhere(_ eq existing)
              case _ =>
          case _ =>
      case _ =>

  def findByFileName(fileName: String, extension: Option[String]): Seq[Page] =
    pages.filter(page => page.path.fileName == fileName && page.path.extension == extension)

object Pages:
  def standAloneExtensions: Seq[String] = FrontMatter.standAloneExtensions

  def isAssetPassThrough(markup: String, sidecar: Option[String]): Boolean =
    FrontMatter.isAssetPassThrough(markup, sidecar)

  /** Sidecar `asset: true` and no internal front matter: copy the file, do not process it.
    * A directory `index` so marked stays a `DirectoryPage` (`passThrough`); write copies the file.
    * Internal `---` plus a sidecar stays markup so `AmbiguousFrontMatter` is reported when the file is read.
    */
  def isAssetPassThrough(sourceDirectory: File, markupPath: Path, sidecar: Option[Path]): Boolean =
    sidecar match
      case None => false
      case Some(path) =>
        Files.readUtf8(path.file(sourceDirectory)) match
          case Left(_) => false
          case Right(text) =>
            FrontMatter.parse(Some(text)).toOption.exists(_.asset) &&
              Files.readUtf8(markupPath.file(sourceDirectory)).toOption.exists: markup =>
                isAssetPassThrough(markup, Some(text))
