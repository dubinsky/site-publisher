package org.podval.tools.publish.site

import org.podval.metadata.Names
import org.podval.store.{Store, Stores}
import org.podval.tools.publish.markup.{AsciiDocMarkup, AssetRef, EntityKind, EntityListSpec, HtmlMarkup,
  Link, MarkdownMarkup, Markup, TeiMarkup, XmlMarkup}
import org.podval.tools.publish.page.{Alias, Alternates, AssetWithSourcePath, CollectionIndex, DirectoryPage,
  EmbeddedAsset, EntityListPage, EntityLists, EntityListsContent, FacsimilePage, FacsimilePages, Feed, FrontMatter,
  GraphJson, GraphPage, MapPage, MarkupPage, MarkupRead, MentionsJson, Page, PageContent, PageParticipation,
  PageSource, PdfPage, PlaceMap, Robots,
  SearchJson, SearchPage, SimpleMarkupPage, Sitemap, StoreContent, StoreIndexPage, StoreIndexes, StoreTree,
  TeiDocumentPage, YearIndexPage}
import org.podval.tools.publish.util.{Files, Strings}
import org.podval.xml.Xml
import java.io.File

final class Pages(site: Site):
  import Pages.{ForMarkup, ForName}

  private var pagesVar: List[Page] = List.empty

  def pages: List[Page] = pagesVar

  private var alternatesVar: Alternates.Index = Alternates.Index.empty

  def alternates: Alternates.Index = alternatesVar

  // First JSON or head render. `load` has already built alternates, so a translation cluster exists.
  private lazy val mentionsVar: MentionsJson.Harvest = MentionsJson.harvest(site)

  private[publish] def mentions: MentionsJson.Harvest = mentionsVar

  // First occupant wins, matching `List.find`. `Page.equals` is path identity, so
  // dropping a page uses `eq` and then promotes the earliest page still listed.
  private var byPath: Map[Path, Page] = Map.empty
  private var bySource: Map[Path, Page] = Map.empty

  // Header pages
  private var headerPagesVar: List[Page] = List.empty
  def headerPages: List[Page] = headerPagesVar

  private def get(path: Path): Option[Page] = byPath.get(path)

  def contains(path: Path): Boolean = byPath.contains(path)

  private def track(page: Page): Unit =
    if !byPath.contains(page.path) then byPath = byPath.updated(page.path, page)
    trackSource(page)

  // Source is often attached after `add` (`claimPage` fills an empty directory).
  private def trackSource(page: Page): Unit =
    page.sourcePath.foreach: source =>
      if !bySource.contains(source) then bySource = bySource.updated(source, page)

  private def removeWhere(drop: Page => Boolean): Unit =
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
    scan(Seq.empty, site.sourceDirectory, None, None)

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
        PageError.Duplicate,
        s"Duplicates for the path $path: ${pages.map(_.title).tail.mkString(", ")}"
      ))

    indexEntities()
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
          site.error(requested, PageError.Unresolved, s"home page not found: $home")
        case Some(target) =>
          val index: Path = Path(DirectoryPage.fileName).html
          get(index) match
            case Some(page) if page.sourcePath.isDefined =>
              site.error(
                index,
                PageError.Duplicate,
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
                PageError.Duplicate,
                s"home: '$home' cannot occupy $index"
              )

  private def resolveHeaderPages(): List[Page] =
    site.config.headerPages.foldLeft(List.empty[Page]): (acc, spec) =>
      val trimmed: String = spec.trim
      if trimmed.isEmpty then acc
      else
        pageForSpec(trimmed) match
          case None =>
            site.error(Path.fromHref(trimmed), PageError.Unresolved, s"header page not found: $trimmed")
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

  private var siteStoreVar: Option[Stores[Store]] = None

  def siteStore: Stores[Store] = siteStoreVar.getOrElse:
    throw IllegalStateException("site store is not attached")

  private var aliasByPrefix: Map[Seq[String], Alias] = Map.empty

  /** Worker table rows: a directory, store, entity-list, or leaf index. A leaf `to` is absent. */
  def collectionAliasEntries: Seq[CollectionAliases.Entry] =
    aliasByPrefix.toSeq.flatMap: (from, alias) =>
      val real: Page = alias.real
      aliasDirectory(real) match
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

  /** Map an inbound URL onto the written file path (Worker / local `serve()`).
    * Collection-alias prefix, collector `/alias/facsimile/P`, then store-tree `resolve`
    * (optional By hops) from each root TEI store and `entityLists` tree. */
  def rewriteRequest(request: Path): Option[Path] =
    findViaAlias(request).map(_.real.path)
      .orElse(findViaStoreTree(request).map(_.real.path))

  private def add(page: Page): Unit =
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
      
  private var selectorHopsVar: Set[Seq[String]] = Set.empty

  def isSelectorHop(directory: Seq[String]): Boolean = selectorHopsVar.contains(directory)

  private def findViaStoreTree(request: Path): Option[Page] =
    // A published sibling (`P.xml`, `P.pdf`) is that file. Only an extensionless URL or `.html` names the page.
    if request.extension.exists(_ != HtmlMarkup.extension) then None
    else
      val segs: Seq[String] = request.withoutHtml.path
      if segs.isEmpty then None
      else
        val url: String = "/" + segs.mkString("/")
        StoreTree.resolveRoots(pages, siteStoreVar).iterator
          .map(tree => StoreTree.pageAt(tree, url))
          .collectFirst { case Some(page) => page }

  // Non-directory occupant: Duplicate and None. The occupant stays. Callers add a created page.
  // Boolean: this page was created and must be added. An empty directory is filled by the caller.
  private def claim(path: Path, sourcePath: Path): Option[(Page, Boolean)] =
    get(path.html) match
      case Some(directory: DirectoryPage) =>
        Some((directory, false))
      case Some(existing) =>
        site.error(
          sourcePath,
          PageError.Duplicate,
          s"$sourcePath collides with ${existing.path}"
        )
        None
      case None =>
        Some((DirectoryPage(site, path.html), true))

  // Note: only (implied) directories are added without sourcePath
  def getOrAddDirectory(path: Path, sourcePath: Path): Option[DirectoryPage] =
    require(path.fileName == DirectoryPage.fileName)
    claim(path, sourcePath).flatMap: (page, addIt) =>
      page match
        case directory: DirectoryPage =>
          if addIt then add(directory)
          Some(directory)
        case _ =>
          None
  
  private def scan(
    path: Seq[String],
    directory: File,
    externalIndex: Option[ForMarkup],
    listedIn: Option[(Path, Set[Path])]
  ): Unit =
    val pathString: String = if path.isEmpty then "/" else path.mkString("/", "/", "/")

    def toPath(sourcePath: Path): Path = site.posts.path(sourcePath).getOrElse(sourcePath)

    val (files: List[File], directories: List[File]) = Files
      .list(directory)
      .filterNot(file =>
        val isIgnored: Boolean = site.ignore.isIgnored(s"$pathString${file.getName}", file.isDirectory)
        if isIgnored then site.log.debug(s"Ignored: $file")
        isIgnored
      )
      .partition(_.isFile)

    var forNames: Map[String, ForName] = files
      .map(file =>
        val (name: String, extension: Option[String]) = Files.nameAndExtension(file.getName)
        Path(path :+ name, extension)
      )
      .groupBy(_.fileName)
      .view
      .mapValues(forName)
      .toMap

    def getForMarkup(name: String): Option[ForMarkup] = forNames.get(name).flatMap: forName =>
      val result = forName.markup
      // Remove from the list of files to add
      if result.isDefined then forNames = forNames.updated(name, forName.copy(markup = None))
      result

    val addDirectory: Boolean = !site.posts.isDirectoryEmptiedOut(path)

    val internalIndex: Option[ForMarkup] = getForMarkup(DirectoryPage.fileName)
    // A file beside the directory (`notes.md` next to `notes/`) is the index when
    // the directory has none. An inner index wins; the beside-file is not a second page.
    val index: Option[ForMarkup] = internalIndex.orElse(externalIndex)
    internalIndex.zip(externalIndex).foreach: (internal, external) =>
      site.error(
        internal.markup,
        PageError.Duplicate,
        s"directory index ${internal.markup} and ${external.markup} both claim this directory"
      )
    if !addDirectory then index.foreach: claimed =>
      site.error(
        claimed.markup,
        PageError.FileName,
        s"index file in a directory that has no page: ${claimed.markup}"
      )

    val sourcePath: Path = Path(path :+ DirectoryPage.fileName)

    val directoryPage: Option[Page] =
      if !addDirectory then None
      else
        val published: Path = toPath(sourcePath)
        index match
          case None => getOrAddDirectory(published, sourcePath)
          case Some(found) if found.passThrough => addPassThroughIndex(found.markup, published)
          case Some(found) =>
            addMarkup(found.markup, found.standAloneFrontMatter, published, found.storeProse)

    // A store with listed files lists only those paths. Empty hrefs keep the
    // filesystem listing and must not inherit the parent's include set: a parent
    // lists `col.xml`, not `col/000.xml`.
    // A rejected name is a list even when every name was rejected.
    // Whitespace-only text is not a list.
    val listedHere: Option[(Path, Set[Path])] =
      directoryPage.flatMap(_.store) match
        case Some(store) if store.hasMembershipList =>
          directoryPage.flatMap(_.sourcePath).map: storeSource =>
            (storeSource, store.resolvedPaths(storeSource).toSet)
        case Some(_) =>
          None
        case None =>
          listedIn

    def isListed(sourcePath: Path): Boolean =
      // A `+reg` reading is not an include. The collection does not have to name it.
      FileName(sourcePath.fileName).reading ||
        listedHere.forall((_, listed) => listed.contains(sourcePath))

    def coversDirectory(dirPath: Seq[String]): Boolean =
      listedHere.forall((_, listed) => listed.exists(_.path.startsWith(dirPath)))

    def notInStore(sourcePath: Path): Unit =
      listedHere.foreach: (storeSource, _) =>
        site.error(sourcePath, PageError.NotInStore, s"not listed in store $storeSource")

    val directory2index: List[(File, Option[ForMarkup])] = directories.flatMap: child =>
      val childPath: Seq[String] = path :+ child.getName
      if coversDirectory(childPath) then Some(child -> getForMarkup(child.getName))
      else
        notInStore(Path(childPath, None))
        None

    forNames.values.foreach: forName =>
      forName.markup.foreach: forMarkup =>
        if isListed(forMarkup.markup) then
          if forMarkup.passThrough then addPassThroughIndex(forMarkup.markup, toPath(forMarkup.markup))
          else addMarkup(
            forMarkup.markup,
            forMarkup.standAloneFrontMatter,
            toPath(forMarkup.markup),
            forMarkup.storeProse
          )
        else notInStore(forMarkup.markup)
      forName.assets.foreach: sourcePath =>
        if isListed(sourcePath) then add(AssetWithSourcePath(site, sourcePath, toPath(sourcePath)))
        else notInStore(sourcePath)

    directory2index.foreach: (child, childIndex) =>
      scan(
        path :+ child.getName,
        child,
        childIndex,
        listedHere
      )

  private def forName(paths: List[Path]): ForName =
    val (markup: List[Path], nonMarkup: List[Path]) = paths.partition(_.extension.flatMap(Markup.forExtension).isDefined)
    // `Path`'s ordering ignores the extension, so the same stem would tie.
    val markupSorted: List[Path] = markup.sortBy(_.toString)
    val (frontMatter, nonFrontMatter) = nonMarkup.partition(path => FrontMatter.isStandAloneExtension(path.extension))
    val frontMatterSorted: List[Path] = frontMatter.sortBy(_.toString)
    if markupSorted.nonEmpty && frontMatterSorted.length > 1 then
      site.error(
        frontMatterSorted.head,
        PageError.AmbiguousFrontMatter,
        s"multiple standalone front-matter files for ${markupSorted.head.fileName}: ${frontMatterSorted.mkString(", ")}"
      )
    val standAlone: Option[Path] = frontMatterSorted.headOption
    // `asset: true` stays today's duplicate. The probe does not record; a file that parses is recorded once in `resolveMarkup`.
    val assetStem: Boolean =
      markupSorted.headOption.exists(head => Pages.isAssetPassThrough(site, head, standAlone))
    val sidecarChoice: Option[(Path, Option[Path])] =
      if assetStem then None
      else
        val xmls: List[Path] = markupSorted.filter(_.extension.contains(XmlMarkup.extension))
        val prose: List[Path] = markupSorted.filter: path =>
          path.extension.flatMap(Markup.forExtension).exists(markup =>
            markup == MarkdownMarkup || markup == AsciiDocMarkup
          )
        val others: List[Path] = markupSorted.filterNot(path => xmls.contains(path) || prose.contains(path))
        if xmls.length == 1 && others.isEmpty && (prose.length == 1 || prose.length == 2) then
          val xml: Path = xmls.head
          MarkupRead.read(
            markup = XmlMarkup,
            site = site,
            sourcePath = xml,
            frontMatterStandAlone = None,
            message = "Probing a same-stem prose file",
            firstReading = false,
            recordErrors = false
          ) match
            case MarkupRead.Parsed(_, element) if TeiMarkup.isStoreRoot(element) =>
              if prose.length == 1 then Some((xml, Some(prose.head)))
              else
                site.error(
                  xml,
                  PageError.Duplicate,
                  s"multiple prose sidecars for ${xml.fileName}: ${prose.mkString(", ")}"
                )
                Some((xml, None))
            case MarkupRead.Malformed(_, _) if prose.length == 1 =>
              // Not installed, and not read again.
              site.error(xml, PageError.MalformedXml, s"malformed XML (${XmlMarkup.name})")
              Some((prose.head, None))
            case _ =>
              None
        else None
    if sidecarChoice.isEmpty && markupSorted.length > 1 then
      site.error(
        markupSorted.head,
        PageError.Duplicate,
        s"multiple markup files for ${markupSorted.head.fileName}: ${markupSorted.mkString(", ")}"
      )
    if markupSorted.isEmpty
    then
      ForName(
        markup = None,
        assets = nonMarkup
      )
    else
      val markupPath: Path = sidecarChoice.map(_._1).getOrElse(markupSorted.head)
      val storeProse: Option[Path] = sidecarChoice.flatMap(_._2)
      // A store page keeps the XML. Pass-through is only the asset stem decided above.
      val passThrough: Boolean = assetStem
      if passThrough && markupPath.fileName != DirectoryPage.fileName then
        ForName(
          markup = None,
          assets = markupPath :: nonFrontMatter
        )
      else
        ForName(
          markup = Some(ForMarkup(
            markup = markupPath,
            standAloneFrontMatter = standAlone,
            passThrough = passThrough,
            storeProse = storeProse
          )),
          assets = nonFrontMatter
        )

  private def addPassThroughIndex(sourcePath: Path, path: Path): Option[Page] =
    claim(path, sourcePath).flatMap: (page, addIt) =>
      page match
        case directory: DirectoryPage =>
          directory.setPassThrough(sourcePath)
          if addIt then add(directory) else trackSource(directory)
          Some(directory)
        case _ =>
          None

  private def addMarkup(
    sourcePath: Path,
    frontMatterStandAlone: Option[Path],
    path: Path,
    storeProse: Option[Path] = None
  ): Option[Page] =
    resolveMarkup(sourcePath, frontMatterStandAlone).flatMap: (markup, parsed) =>
      claimPage(path, sourcePath).map: (markupPage, addIt) =>
        val pageSource: PageSource = PageSource(
          page = markupPage,
          markup = markup,
          sourcePath = sourcePath,
          frontMatterStandAlone = frontMatterStandAlone
        )
        markupPage.setSource(pageSource)
        parsed.foreach(read => pageSource.cache(read.frontMatter, read.xml))
        storeProse.foreach: prosePath =>
          val proseMarkup: Markup = prosePath.extension.flatMap(Markup.forExtension).get
          val proseSource: PageSource = PageSource(
            page = markupPage,
            markup = proseMarkup,
            sourcePath = prosePath,
            frontMatterStandAlone = None
          )
          markupPage.setStoreProse(proseSource)
          // Before `throwIfErrors`. `pin` retains this read.
          proseSource.content
        if addIt then add(markupPage) else trackSource(markupPage)
        markupPage

  // `None` skips the file: unknown dialect, or a malformed read
  // (`MalformedXml` is already recorded). A known root is `(markup, Some(parsed))`.
  private def resolveMarkup(
    sourcePath: Path,
    frontMatterStandAlone: Option[Path]
  ): Option[(Markup, Option[MarkupRead.Parsed])] =
    if !sourcePath.extension.contains(XmlMarkup.extension) then
      // forName() only passes markup extensions.
      val markup: Markup = sourcePath.extension.flatMap(Markup.forExtension).get
      Some(markup, None)
    else
      MarkupRead.read(
        markup = XmlMarkup,
        site = site,
        sourcePath = sourcePath,
        frontMatterStandAlone = frontMatterStandAlone,
        message = "Reading to disambiguate XML dialect",
        firstReading = true
      ) match
        case parsed @ MarkupRead.Parsed(_, xml) =>
          Markup.forElement(xml.getName.localName) match
            case Some(markup) => Some(markup, Some(parsed))
            case None =>
              site.error(
                sourcePath,
                PageError.UnknownXml,
                s"unknown XML root '${xml.getName.qName}'"
              )
              None
        case MarkupRead.Malformed(_, _) =>
          None

  // An empty `DirectoryPage` is the placeholder `getOrAddDirectory` created for this
  // directory. Anything else already occupies the published path.
  private def claimPage(path: Path, sourcePath: Path): Option[(MarkupPage, Boolean)] =
    if path.fileName == DirectoryPage.fileName then
      claim(path, sourcePath).flatMap: (page, addIt) =>
        page match
          case directory: DirectoryPage if directory.source.isEmpty =>
            Some((directory, addIt))
          case existing =>
            site.error(
              sourcePath,
              PageError.Duplicate,
              s"$sourcePath collides with ${existing.path}"
            )
            None
    else
      get(path.html) match
        case Some(existing) =>
          site.error(
            sourcePath,
            PageError.Duplicate,
            s"$sourcePath collides with ${existing.path}"
          )
          None
        case None =>
          Some((SimpleMarkupPage(site, path.html), true))

  private def resolveStores(): Unit =
    var hops: Set[Seq[String]] = Set.empty
    def isAuthoredDirectory(dir: Seq[String]): Boolean =
      get(Path(dir :+ DirectoryPage.fileName *).html).exists(_.source.isDefined)
    pages.foreach:
      case page: MarkupPage =>
        page.store.foreach: store =>
          if store.hasMembershipList then
            val children: List[Page] = store.bind(page, findBySource)
            val listed: List[Page] = CollectionIndex.listingChildren(store, children)
            store.setBoundChildren(listed)
            page match
              case directory: DirectoryPage =>
                directory.setStoreChildren(listed)
              case _ =>
            hops = hops ++ StoreContent.selectorHops(
              page.sourcePath.get.indexedDirectory,
              store.hrefSelectors.flatten,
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
                site.error(source, PageError.StoreCycle, message)
    pages.foreach:
      case page: MarkupPage if page.store.exists(_.hasMembershipList) =>
        walkStoreCycles(page, Nil)
      case _ =>

    selectorHopsVar = hops
    removeWhere(isHopPage)
    pages.foreach:
      case page: MarkupPage =>
        page.store.filter(_.hasMembershipList).foreach: store =>
          store.reportUnlisted(page, pages)
      case _ =>

  private def isHopPage(page: Page): Boolean =
    page.isDirectory && page.source.isEmpty && selectorHopsVar.contains(page.path.path.init)

  private def findBySource(sourcePath: Path): Option[Page] =
    bySource.get(sourcePath)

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
              PageError.Duplicate,
              s"$what collides with $existing"
            )
            false

  private def isMarkupProse(page: MarkupPage): Boolean =
    page.doc.exists(_.asMarkup.isDefined)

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
      site.error(source, PageError.Unresolved, s"$what is empty")
    else
      aliasByPrefix.get(key) match
        case Some(existing) if existing.real == target.real =>
          ()
        case Some(existing) =>
          site.error(
            source,
            PageError.Duplicate,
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
                PageError.Duplicate,
                s"$what '$name' collides with $other"
              )
            case None =>
              aliasByPrefix = aliasByPrefix.updated(key, new Alias(site, target.real, short.html))

  // Entity refs (`persName` / `placeName` / `orgName` `@ref`) look up (kind, filename)
  // and do not title-walk.
  def find(
    path: Path,
    mode: PathMatch,
    kind: Option[EntityKind]
  ): Option[Page] =
    kind match
      case Some(entityKind) =>
        findEntity(path, entityKind)
      case None =>
        // Exact path first so `/P/index.html` is the chunked TOC, not title-walked to `/P.html`.
        findExact(path)
          .orElse(findViaAlias(path))
          .orElse(findViaStoreTree(path))
          .orElse(findWalk(path, mode))

  private def findExact(path: Path): Option[Page] =
    get(path).orElse(if path.extension.isEmpty then get(path.html) else None)

  private def findWalk(path: Path, mode: PathMatch): Option[Page] =
    pages.flatMap(page => is(page, path, mode)).headOption

  // `/short/child` is `child` under the page that permalink/alias `short` names, when that
  // page is a directory or a TEI `store`/`collection`. Exact `/short` is the target itself.
  // A different extension on that stem (`/search.json` next to the `/search` page) is another file.
  // Does not recurse through `find` (the expanded path still starts with the alias prefix).
  private[site] def findViaAlias(path: Path): Option[Page] =
    val segments: Seq[String] = path.path
    if segments.isEmpty then None
    else
      (segments.length until 0 by -1)
        .flatMap: prefixLen =>
          aliasByPrefix.get(segments.take(prefixLen)).flatMap: alias =>
            val remainder: Seq[String] = segments.drop(prefixLen)
            if remainder.isEmpty then Option.when(namesAliasedPage(path, alias.real))(alias.real)
            else findUnderAliased(alias.real, remainder, path.extension)
        .headOption

  // Extensionless `/search` and `/search.html` name the page. `/search.json` does not.
  private def namesAliasedPage(request: Path, real: Page): Boolean =
    request.extension.isEmpty || request.extension == real.path.extension

  private def aliasDirectory(page: Page): Option[Seq[String]] =
    if page.doc.exists(_.asEntityLists.isDefined) then
      Some(EntityLists.prefix(page)).filter(_.nonEmpty)
    else if page.isDirectory then Some(page.path.path.init)
    else if page.store.isDefined then Some(page.path.withoutHtml.path)
    else None

  private def findUnderAliased(
    real: Page,
    remainder: Seq[String],
    extension: Option[String]
  ): Option[Page] =
    if remainder.isEmpty then None
    else
      aliasDirectory(real).flatMap: dir =>
        def lookup(segs: Seq[String]): Option[Page] =
          val joined: Path = Path(Path.normalize(dir ++ segs), extension)
          findExact(joined)
            .orElse(findBySourceUnder(real, segs))
            .orElse(findFacsimileOf(real, dir, segs))
            .orElse(findWalk(joined, PathMatch.Full))
        FacsimilePages.inboundRemainder(remainder).flatMap(lookup).orElse(lookup(remainder))

  // Translation `/alias/facsimile/P-xx` has no viewer page; use the original's.
  private def findFacsimileOf(real: Page, dir: Seq[String], segs: Seq[String]): Option[Page] =
    segs match
      case Seq(name, FacsimilePages.fileName) =>
        findExact(Path(Path.normalize(dir :+ name)))
          .orElse(findBySourceUnder(real, Seq(name)))
          .flatMap(facsimilePage)
      case _ => None

  private def findBySourceUnder(real: Page, remainder: Seq[String]): Option[Page] =
    real.sourcePath.flatMap: source =>
      val want: Seq[String] = source.indexedDirectory ++ remainder
      pages.find(_.sourcePath.exists(_.path == want))

  private var entityByKindAndId: Map[(EntityKind, String), Page] = Map.empty

  private def indexEntities(): Unit =
    val grouped: Map[(EntityKind, String), List[Page]] = pages.flatMap: page =>
      for
        source <- page.source if source.markup == TeiMarkup
        kind <- page.entityKind
        sourcePath <- page.sourcePath
      yield (kind, sourcePath.fileName) -> page
    .groupMap(_._1)(_._2)

    entityByKindAndId = grouped.flatMap:
      case (key, List(page)) =>
        Some(key -> page)
      case ((kind, id), duplicates) =>
        duplicates.foreach: page =>
          site.error(
            page.sourcePath.getOrElse(page.path),
            PageError.Duplicate,
            s"duplicate ${kind.element} entity '$id'"
          )
        None

  private def findEntity(path: Path, entityKind: EntityKind): Option[Page] =
    if path.extension.nonEmpty || path.path.size != 1 then None
    else entityByKindAndId.get((entityKind, path.fileName))

  // path could be `name`, `path/name`(?) - or empty, for intrapage links.
  // fragment could be `#section`, `#section#subsection`, `#^block`, or #id.
  def resolve(
    ref: String,
    kind: Option[EntityKind],
    from: Page
  ): Option[Link] =
    val (pathStringRaw: String, fragmentStr: Option[String]) = Strings.splitFirst(ref, '#')
    val pathString: String = pathStringRaw.trim
    val href: Href = Href.parse(pathString)
    val path: Path =
      if pathString.isEmpty then Path.root
      else if href.absolute || href.relativeFile then from.path.resolveFrom(pathString)
      else href.path

    val to: Option[Page] =
      if pathString.isEmpty
      then Some(from)
      else find(path, href.findMode, kind)

    to.map: to =>
      val fragment: Option[Link.ToFragment] = fragmentStr.map(_.trim).filter(_.nonEmpty).flatMap: fragment =>
        val content: Option[PageContent] = to.real.content
        val resolved: Option[Link.ToFragment] =
          if fragment.startsWith("^")
          then content.flatMap(_.blocks.resolve(id = fragment.substring(1).trim))
          else if fragment.contains("#")
          then content.map(_.toc).flatMap(_.resolveSection(names = fragment.split('#').map(_.trim).toSeq))
          else content.flatMap(_.ids.resolve(fragment)).orElse(
            content.map(_.toc).flatMap(_.resolveSection(names = Seq(fragment.trim)))
          )
        // A generated page has no authored ids, except where the file supplies them.
        // The year index, a name-list page, and a catalog that inlines one list keep
        // the generated ids even when a file is rendered above that list.
        val generated: Boolean =
          content.isEmpty || to.real.keepUnauthoredFragment
        resolved.orElse(Option.when(generated)(Link.ToId(fragment)))

      Link(
        page = to,
        isIntrapage = from == to,
        fragment = fragment
      )

  def resolveAsset(
    element: Xml.Element,
    from: Page,
    errorReporter: PageErrorReporter,
    reportMissing: Boolean
  ): Xml.Element =
    AssetRef.resourceAttr(element).flatMap(attr =>
      element.get(attr).map(_.trim).filter(_.nonEmpty).map(attr -> _)
    ) match
      case None => element
      case Some((attr, ref)) =>
        val (pathStringRaw: String, fragment: Option[String]) = Strings.splitFirst(ref, '#')
        val pathString: String = pathStringRaw.trim
        val isWiki: Boolean = AssetRef.isWikiEmbed(element)
        val stripped: Xml.Element = AssetRef.clearWikiEmbed(element)
        val href: Href = Href.parse(pathString)
        if pathString.isEmpty || !from.site.isInternalLink(pathString, errorReporter) then stripped
        else if !href.asset then stripped
        else lookupAsset(href, pathString, from, isWiki) match
          case None =>
            if reportMissing then
              errorReporter.error(PageError.MissingAsset, s"missing asset '$ref'")
            stripped.add(AssetRef.UnresolvedClass)
          case Some(page) =>
            val url: String = page.path.toString + fragment.fold("")(f => s"#$f")
            stripped.set(attr, url)

  private def lookupAsset(href: Href, pathString: String, from: Page, isWiki: Boolean): Option[Page] =
    val absolute: Boolean = href.absolute || (isWiki && pathString.contains("/"))
    val base: Seq[String] = if absolute || from.path.path.isEmpty then Seq.empty else from.path.path.init
    val path: Path = Path(Path.normalize(base ++ href.segments), href.extension)
    find(path, PathMatch.Full, kind = None).orElse:
      if !isWiki || pathString.contains('/') then None
      else
        findByFileName(href.name, href.extension) match
          case Seq(one) => Some(one)
          case _ => None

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
              PageError.Duplicate,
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

  private def is(page: Page, path: Path, mode: PathMatch): Option[Page] =
    isPath(page, path, mode).orElse(
      Option.when(page.sourcePath.exists(isSourcePath(_, path, mode)))(page)
    )

  private def isPath(page: Page, path: Path, mode: PathMatch): Option[Page] =
    def loop(current: Page, names: Seq[String]): Option[Page] =
      val name: String = names.last
      val init: Seq[String] = names.init
      val done: Boolean = init.isEmpty
      // `titleFromPath` does not read content. `title` parses on a cache miss.
      val is: Boolean = current.titleFromPath == name || current.title == name
      Option.when(is)(page).flatMap: (to: Page) =>
        current.parent match
          case None =>
            Option.when(done)(to)
          case Some(parent) =>
            if done
            then Option.when(mode == PathMatch.Suffix)(to)
            else loop(parent, init)

    if !isExtension(page.path, path) || path.path.isEmpty then None
    else loop(page, path.path)

  // Source-path segments, so a link to the file still resolves after posts or a permalink move the published path.
  // Full requires the whole source path. Suffix may match a trailing run of segments.
  private def isSourcePath(sourcePath: Path, path: Path, mode: PathMatch): Boolean =
    isExtension(sourcePath, path) && (
      if mode == PathMatch.Full
      then sourcePath.path == path.path
      else sourcePath.path.endsWith(path.path)
      )

  private def isExtension(pagePath: Path, path: Path): Boolean =
    path.extension.fold(true)(pagePath.extension.contains)

object Pages:
  /** Sidecar `asset: true` and no internal front matter: copy the file, do not process it.
    * A directory `index` so marked stays a `DirectoryPage` (`passThrough`); write copies the file.
    * Internal `---` plus a sidecar stays markup so `AmbiguousFrontMatter` is reported when the file is read.
    */
  def isAssetPassThrough(site: Site, markupPath: Path, sidecar: Option[Path]): Boolean =
    sidecar match
      case None => false
      case Some(path) =>
        Files.readUtf8(site.sourceFile(path)) match
          case Left(_) => false
          case Right(text) =>
            FrontMatter.parse(Some(text)).toOption.exists(_.asset) &&
              Files.readUtf8(site.sourceFile(markupPath)).toOption.exists: markup =>
                FrontMatter.isAssetPassThrough(markup, Some(text))

  private final class ForMarkup(
    val markup: Path,
    val standAloneFrontMatter: Option[Path],
    val passThrough: Boolean = false,
    val storeProse: Option[Path] = None
  )

  private final case class ForName(
    markup: Option[ForMarkup],
    assets: List[Path]
  )
