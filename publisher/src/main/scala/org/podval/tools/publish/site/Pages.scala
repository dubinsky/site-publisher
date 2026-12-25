package org.podval.tools.publish.site

import org.podval.metadata.Names
import org.podval.store.{Store, Stores}
import org.podval.tools.publish.markup.{EntityKind, EntityListSpec, FrontMatter, PageErrorKind, PageErrorReporter}
import org.podval.tools.publish.page.{Alias, Alternates, DirectoryPage,
  EmbeddedAsset, EntityListPage, EntityLists, EntityListsContent, FacsimilePage, FacsimilePages, Feed,
  FullMarkupPage, GraphJson, GraphPage, NotFound, ResolvedLink, MapPage, MarkupPage, MentionsJson, Page, PageParticipation,
  PageRegistry, PageResolver, PageScanner, PageSource, PlaceMap, Robots,
  SearchJson, SearchPage, Sitemap, StoreBind, StoreIndexPage, StoreIndexes, StoreTree,
  YearIndexPage}
import org.podval.tools.publish.path.{Path, PathMatch}
import org.podval.xml.Xml

final class Pages(private[publish] val site: Site):
  private val registry: PageRegistry = new PageRegistry
  private var siteStoreVar: Option[Stores[Store]] = None
  private lazy val resolver: PageResolver = new PageResolver(site, registry, this, () => siteStoreVar)
  private lazy val scanner: PageScanner = new PageScanner(site, registry, this)

  registry.setOnChange(() => invalidateIndexes())

  def pages: List[Page] = registry.pages

  def contains(path: Path): Boolean = registry.contains(path)

  private[publish] def get(path: Path): Option[Page] = registry.get(path)

  private def add(page: Page): Unit = registry.add(page)

  private[publish] def removeWhere(drop: Page => Boolean): Unit = registry.removeWhere(drop)

  private[publish] def findBySource(sourcePath: Path): Option[Page] = registry.findBySource(sourcePath)

  private var directoryChildrenVar: Option[Map[Seq[String], List[Page]]] = None
  private var pathChildrenVar: Option[Map[Seq[String], List[Page]]] = None
  private var originalsVar: Option[Map[(Seq[String], String), Page]] = None
  private var entityMembersVar: Option[Map[(EntityKind, Option[String]), Seq[Page]]] = None
  private var entityListsByPrefixVar: Option[Map[Seq[String], Map[String, EntityListPage]]] = None
  private var rootStoresVar: Option[Seq[Page]] = None
  private var fileNameIndexVar: Option[Map[(String, Option[String]), Seq[Page]]] = None

  private def invalidateIndexes(): Unit =
    directoryChildrenVar = None
    pathChildrenVar = None
    originalsVar = None
    entityMembersVar = None
    entityListsByPrefixVar = None
    rootStoresVar = None
    fileNameIndexVar = None

  /** Directory listing children. `containingDirectory` is valid only after selector hops. */
  private[publish] def listedChildren(directory: DirectoryPage): List[Page] =
    val index: Map[Seq[String], List[Page]] = directoryChildrenVar.getOrElse:
      val built: Map[Seq[String], List[Page]] = pages
        .filter(page => page.listedInDirectory)
        .groupBy(_.containingDirectory)
        .view
        .mapValues(_.toList)
        .toMap
      directoryChildrenVar = Some(built)
      built
    index.getOrElse(directory.path.path.init, Nil).filterNot(_ eq directory)

  private def pathChildren: Map[Seq[String], List[Page]] =
    pathChildrenVar.getOrElse:
      val built: Map[Seq[String], List[Page]] = pages
        .filterNot(_.isDirectory)
        .groupBy(_.path.path.init)
        .view
        .mapValues(_.toList)
        .toMap
      pathChildrenVar = Some(built)
      built

  private[publish] def originalsUnder(directory: DirectoryPage): List[Page] =
    pathChildren
      .getOrElse(directory.path.path.init, Nil)
      .filter(page => page.listedInDirectory || page.leafIndex)
      .filterNot(_.isTranslation)
      .filterNot(_.isReading)
      .sortBy(_.baseName)

  private[publish] def originalSibling(directory: DirectoryPage, base: String): Option[Page] =
    val index: Map[(Seq[String], String), Page] = originalsVar.getOrElse:
      val built: Map[(Seq[String], String), Page] = pages.foldLeft(Map.empty[(Seq[String], String), Page]):
        (acc, sibling) =>
          sibling match
            case full: FullMarkupPage
              if !full.isDirectory && !full.isTranslation && !full.isReading =>
              val directory: Seq[String] = full.containingDirectory
              if directory.isEmpty then acc
              else
                val key: (Seq[String], String) = (directory, full.baseName)
                if acc.contains(key) then acc else acc.updated(key, full)
            case _ => acc
      originalsVar = Some(built)
      built
    index.get((directory.path.path.init, base))

  private[publish] def entityMembers(kind: EntityKind, role: Option[String]): Seq[Page] =
    val index: Map[(EntityKind, Option[String]), Seq[Page]] = entityMembersVar.getOrElse:
      val grouped: Map[(EntityKind, Option[String]), Seq[Page]] = pages
        .flatMap: page =>
          page.entityKind.map(entityKind => (entityKind, page.entityRole) -> page)
        .groupMap(_._1)(_._2)
      entityMembersVar = Some(grouped)
      grouped
    index.getOrElse((kind, role), Seq.empty)

  private[publish] def entityListPages(prefix: Seq[String]): Map[String, EntityListPage] =
    val index: Map[Seq[String], Map[String, EntityListPage]] = entityListsByPrefixVar.getOrElse:
      val built: Map[Seq[String], Map[String, EntityListPage]] = pages
        .collect:
          case list: EntityListPage => list
        .groupBy(_.path.path.init)
        .view
        .mapValues(_.map(list => list.spec.id -> list).toMap)
        .toMap
      entityListsByPrefixVar = Some(built)
      built
    index.getOrElse(prefix, Map.empty)

  private[publish] def rootStores: Seq[Page] =
    rootStoresVar.getOrElse:
      val built: Seq[Page] = pages.filter(StoreIndexes.isRootStore)
      rootStoresVar = Some(built)
      built

  /** Authored sources whose path starts with `prefix`. Used by the unlisted-store check. */
  private[publish] def sourcesStartingWith(prefix: Seq[String]): Seq[Path] =
    pages.flatMap(_.sourcePath).filter(_.path.startsWith(prefix))

  private[publish] def facsimileOf(document: Page): Option[FacsimilePage] =
    registry.facsimileOf(document)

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

  def redirectRequest(pathname: String): Option[String] =
    CollectionAliases.redirectTarget(pathname, collectionAliasEntries).orElse:
      rewriteRequest(Path.fromHref(pathname)).flatMap: written =>
        val target: String = CollectionAliases.canonicalPath(written, collectionAliasEntries).written
        Option.when(target != pathname)(target)

  def resolve(
    ref: String,
    kind: Option[EntityKind],
    from: Page,
    containing: Option[Path] = None
  ): Option[ResolvedLink] = resolver.resolve(ref, kind, from, containing)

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
    get(FacsimilePages.path(original)) match
      case Some(viewer: FacsimilePage) => Some(viewer)
      case _ => facsimileOf(original)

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
    if get(NotFound.path).isEmpty then add(NotFound(site))

    resolveStores()
    addStoreIndexes()
    addMapPage()
    installSearchAlias()
    installHome()
    headerPagesVar = resolveHeaderPages()

    resolver.indexEntities()
    resolveEntityLists()
    // After entity-list pages exist. Earlier `resolveOption` reads must not stick.
    pages.foreach(page => StoreTree.node(page).freeze())
    siteStoreVar = Some(StoreTree.siteStore(pages, Names(site.config.title)))
    installCollectionAliases()

    // Report conflicting pages after entity lists and collection aliases exist.
    pages
      .groupBy(_.path)
      .filter(_._2.length > 1)
      .toList
      .foreach((path: Path, pages: List[Page]) => site.error(
        path,
        PageErrorKind.Duplicate,
        s"Duplicates for the path $path: ${pages.map(page =>
          page.sourcePath.fold(page.title)(source => s"${page.title} ($source)")
        ).mkString(", ")}"
      ))

    alternatesVar = Alternates.build(site)
    Page.reportReadings(site)

    site.errorLog.throwIfErrors()

  private def installHome(): Unit =
    site.config.home.foreach: home =>
      val written: String = home.configSpelling
      val target: Option[Page] = pageForSpec(home)
      target match
        case None =>
          site.error(home, PageErrorKind.Unresolved, s"home page not found: $written")
        case Some(target) =>
          configuredHomeVar = Some(target)
          val index: Path = Path(DirectoryPage.fileName).html
          get(index) match
            case Some(page) if page.sourcePath.isDefined =>
              site.error(
                index,
                PageErrorKind.Duplicate,
                s"home: '$written' cannot coexist with an authored index"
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
                s"home: '$written' cannot occupy $index"
              )

  private def resolveHeaderPages(): List[Page] =
    site.config.headerPages.foldLeft(List.empty[Page]): (acc, spec) =>
      pageForSpec(spec) match
        case None =>
          site.error(
            spec,
            PageErrorKind.Unresolved,
            s"header page not found: ${spec.configSpelling}"
          )
          acc
        case Some(page) =>
          if acc.exists(_.path == page.path) then acc
          else acc :+ page

  private[publish] def pageForSpec(requested: Path): Option[Page] =
    find(requested, PathMatch.Full, kind = None)
      .orElse(Option.when(requested.extension.isEmpty)(find(requested.html, PathMatch.Full, kind = None)).flatten)

  private def installCollectionAliases(): Unit =
    StoreTree.aliasPages(siteStore).foreach: (segment, target) =>
      installAliasKey(Seq(segment), target, "collection alias", segment)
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

  private var selectorHopsVar: Set[Seq[String]] = Set.empty

  def isSelectorHop(directory: Seq[String]): Boolean = selectorHopsVar.contains(directory)

  private[publish] def setSelectorHops(hops: Set[Seq[String]]): Unit =
    selectorHopsVar = hops
    directoryChildrenVar = None
    originalsVar = None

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
    installAliasKey(Path.fromHref(name).path, target, what, name)

  private def installAliasKey(key: Seq[String], target: Page, what: String, display: String): Unit =
    val source: Path = target.sourcePath.getOrElse(target.path)
    if key.isEmpty then
      site.error(source, PageErrorKind.Unresolved, s"$what is empty")
    else
      val shortHtml: Path = Path(key*).html
      aliasByPrefix.get(key) match
        case Some(existing) if existing.real == target.real =>
          ()
        case Some(existing) =>
          site.error(
            source,
            PageErrorKind.Duplicate,
            s"$what '$display' collides with $existing"
          )
        case None =>
          get(shortHtml) match
            case Some(other) if other.real == target.real =>
              aliasByPrefix = aliasByPrefix.updated(key, other match
                case alias: Alias => alias
                case _ => new Alias(site, target.real, shortHtml)
              )
            case Some(other) =>
              site.error(
                source,
                PageErrorKind.Duplicate,
                s"$what '$display' collides with $other"
              )
            case None =>
              aliasByPrefix = aliasByPrefix.updated(key, new Alias(site, target.real, shortHtml))

  private def resolveEntityLists(): Unit =
    pages.foreach: page =>
      page.doc.flatMap(_.asEntityLists).foreach: lists =>
        absorbInlineList(page, lists)
        val built: List[EntityListPage] = EntityLists.listPages(page, lists.index)
        val keptPages: List[EntityListPage] = built.filter(absorbAtPath)
        keptPages.foreach(add)
        keptPages.foreach(_.setSiblings(keptPages))
        addMentionsFiles(page, lists.index)

  private def addMentionsFiles(catalog: Page, index: EntityListSpec.Decoded): Unit =
    EntityLists.kept(index, site).foreach: (spec, members) =>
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
        EntityLists.kept(lists.index, site) match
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
    val index: Map[(String, Option[String]), Seq[Page]] = fileNameIndexVar.getOrElse:
      val built: Map[(String, Option[String]), Seq[Page]] = pages.groupBy(page =>
        (page.path.fileName, page.path.extension)
      )
      fileNameIndexVar = Some(built)
      built
    index.getOrElse((fileName, extension), Seq.empty)

object Pages:
  def standAloneExtensions: Seq[String] = FrontMatter.standAloneExtensions
