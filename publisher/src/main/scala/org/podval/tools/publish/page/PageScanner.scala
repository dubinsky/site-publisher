package org.podval.tools.publish.page

import org.podval.tools.publish.markup.{AsciiDocMarkup, FrontMatter, MarkdownMarkup, Markup, PageErrorKind, XmlMarkup,
  XmlRoot}
import org.podval.tools.publish.path.Path
import org.podval.tools.publish.prose.FrontMatterFence
import org.podval.tools.publish.site.{Pages, Site}
import org.podval.tools.publish.util.Files
import org.podval.xml.Xml
import java.io.File
import java.time.LocalDate

private[publish] final class PageScanner(
  site: Site,
  registry: PageRegistry,
  pages: Pages
):
  // Sidecar probe already parsed this XML. `resolveMarkup` reuses that tree and still records first-reading errors.
  private var probedXml: Map[Path, Xml.Element] = Map.empty
  import PageScanner.{ForMarkup, ForName}
  private[publish] def scan(
    path: Seq[String],
    directory: File,
    externalIndex: Option[ForMarkup],
    listedIn: Option[(Path, Set[Path])]
  ): Unit =
    def toPath(sourcePath: Path): (Path, Option[LocalDate]) =
      site.posts.path(sourcePath) match
        case Some((published, day)) => (published, Some(day))
        case None => (sourcePath, None)

    val (files: List[File], directories: List[File]) = Files
      .list(directory)
      .filterNot(file =>
        val isIgnored: Boolean =
          site.ignore.isIgnored(site.ignore.relativePath(path, file.getName), file.isDirectory)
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
        PageErrorKind.Duplicate,
        s"directory index ${internal.markup} and ${external.markup} both claim this directory"
      )
    if !addDirectory then index.foreach: claimed =>
      site.error(
        claimed.markup,
        PageErrorKind.FileName,
        s"index file in a directory that has no page: ${claimed.markup}"
      )

    val sourcePath: Path = Path(path :+ DirectoryPage.fileName)

    val directoryPage: Option[Page] =
      if !addDirectory then None
      else
        val (published, postDay) = toPath(sourcePath)
        index match
          case None =>
            val directory: Option[DirectoryPage] = pages.getOrAddDirectory(published, sourcePath)
            postDay.foreach(day => directory.foreach(_.rememberPostDate(day)))
            directory
          case Some(found) if found.passThrough => addPassThroughIndex(found.markup, published, postDay)
          case Some(found) =>
            addMarkup(found.markup, found.standAloneFrontMatter, published, found.storeProse, postDay)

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
      StoreBind.mayBeUnlisted(sourcePath) ||
        listedHere.forall((_, listed) => listed.contains(sourcePath))

    def coversDirectory(dirPath: Seq[String]): Boolean =
      listedHere.forall((_, listed) => listed.exists(_.path.startsWith(dirPath)))

    def notInStore(sourcePath: Path): Unit =
      listedHere.foreach: (storeSource, _) =>
        site.error(sourcePath, PageErrorKind.NotInStore, s"not listed in store $storeSource")

    val directory2index: List[(File, Option[ForMarkup])] = directories.flatMap: child =>
      val childPath: Seq[String] = path :+ child.getName
      if coversDirectory(childPath) then Some(child -> getForMarkup(child.getName))
      else
        notInStore(Path(childPath, None))
        None

    forNames.toSeq.sortBy(_._1).foreach: (_, forName) =>
      forName.markup.foreach: forMarkup =>
        val (published, postDay) = toPath(forMarkup.markup)
        if isListed(forMarkup.markup) then
          if forMarkup.passThrough then addPassThroughIndex(forMarkup.markup, published, postDay)
          else addMarkup(
            forMarkup.markup,
            forMarkup.standAloneFrontMatter,
            published,
            forMarkup.storeProse,
            postDay
          )
        else notInStore(forMarkup.markup)
      forName.assets.foreach: sourcePath =>
        if isListed(sourcePath) then
          val (published, _) = toPath(sourcePath)
          registry.add(AssetWithSourcePath(site, sourcePath, published))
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
        PageErrorKind.AmbiguousFrontMatter,
        s"multiple standalone front-matter files for ${markupSorted.head.fileName}: ${frontMatterSorted.mkString(", ")}"
      )
    val standAlone: Option[Path] = frontMatterSorted.headOption
    // `asset: true` stays today's duplicate. The probe does not record; a file that parses is recorded once in `resolveMarkup`.
    val assetStem: Boolean =
      markupSorted.headOption.exists: head =>
        val markupRead = Files.readUtf8(head.file(site.sourceDirectory))
        val sideRead = standAlone.map(path => Files.readUtf8(path.file(site.sourceDirectory)))
        FrontMatterFence.passThrough(markupRead, sideRead) == FrontMatterFence.Pass.Asset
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
            case parsed @ MarkupRead.Parsed(_, element) =>
              probedXml = probedXml.updated(xml, parsed.xml)
              if XmlRoot.of(element.getName.localName).contains(XmlRoot.Store) then
                if prose.length == 1 then Some((xml, Some(prose.head)))
                else
                  site.error(
                    xml,
                    PageErrorKind.Duplicate,
                    s"multiple prose sidecars for ${xml.fileName}: ${prose.mkString(", ")}"
                  )
                  Some((xml, None))
              else None
            case MarkupRead.Malformed(_, _) if prose.length == 1 =>
              // Not installed, and not read again.
              site.error(xml, PageErrorKind.MalformedXml, s"malformed XML (${XmlMarkup.name})")
              Some((prose.head, None))
            case _ =>
              None
        else None
    if sidecarChoice.isEmpty && markupSorted.length > 1 then
      site.error(
        markupSorted.head,
        PageErrorKind.Duplicate,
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
      val storeProse: Option[(Path, Markup)] = sidecarChoice.flatMap(_._2).flatMap: prosePath =>
        prosePath.extension.flatMap(Markup.forExtension).map(markup => (prosePath, markup))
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

  private def addPassThroughIndex(sourcePath: Path, path: Path, postDay: Option[LocalDate]): Option[Page] =
    pages.claim(path, sourcePath).flatMap: (page, addIt) =>
      page match
        case directory: DirectoryPage =>
          postDay.foreach(directory.rememberPostDate)
          directory.setPassThrough(sourcePath)
          if addIt then registry.add(directory) else registry.trackSource(directory)
          Some(directory)
        case _ =>
          None

  private def addMarkup(
    sourcePath: Path,
    frontMatterStandAlone: Option[Path],
    path: Path,
    storeProse: Option[(Path, Markup)] = None,
    postDay: Option[LocalDate] = None
  ): Option[Page] =
    resolveMarkup(sourcePath, frontMatterStandAlone).flatMap: (markup, parsed) =>
      claimPage(path, sourcePath).map: (markupPage, addIt) =>
        postDay.foreach(markupPage.rememberPostDate)
        val pageSource: PageSource = PageSource(
          page = markupPage,
          markup = markup,
          sourcePath = sourcePath,
          frontMatterStandAlone = frontMatterStandAlone
        )
        markupPage.setSource(pageSource)
        parsed.foreach(read => pageSource.cache(read.frontMatter, read.xml))
        storeProse.foreach: (prosePath, proseMarkup) =>
          val proseSource: PageSource = PageSource(
            page = markupPage,
            markup = proseMarkup,
            sourcePath = prosePath,
            frontMatterStandAlone = None
          )
          markupPage.setStoreProse(proseSource)
          // Before `throwIfErrors`. `pin` retains this read.
          proseSource.content
        if addIt then registry.add(markupPage) else registry.trackSource(markupPage)
        markupPage

  // `None` skips the file: unknown dialect, or a malformed read
  // (`MalformedXml` is already recorded). A known root is `(markup, Some(parsed))`.
  private def resolveMarkup(
    sourcePath: Path,
    frontMatterStandAlone: Option[Path]
  ): Option[(Markup, Option[MarkupRead.Parsed])] =
    if !sourcePath.extension.contains(XmlMarkup.extension) then
      // forName() only passes markup extensions.
      sourcePath.extension.flatMap(Markup.forExtension).map(markup => (markup, None))
    else
      MarkupRead.read(
        markup = XmlMarkup,
        site = site,
        sourcePath = sourcePath,
        frontMatterStandAlone = frontMatterStandAlone,
        message = "Reading to disambiguate XML dialect",
        firstReading = true,
        parsedXml = probedXml.get(sourcePath)
      ) match
        case parsed @ MarkupRead.Parsed(_, xml) =>
          Markup.forElement(xml.getName.localName) match
            case Some(markup) => Some(markup, Some(parsed))
            case None =>
              site.error(
                sourcePath,
                PageErrorKind.UnknownXml,
                s"unknown XML root '${xml.getName.qName}'"
              )
              None
        case MarkupRead.Malformed(_, _) =>
          None

  // An empty `DirectoryPage` is the placeholder `getOrAddDirectory` created for this
  // directory. Anything else already occupies the published path.
  private def claimPage(path: Path, sourcePath: Path): Option[(MarkupPage, Boolean)] =
    if path.fileName == DirectoryPage.fileName then
      pages.claim(path, sourcePath).flatMap: (page, addIt) =>
        page match
          case directory: DirectoryPage if directory.source.isEmpty =>
            Some((directory, addIt))
          case existing =>
            site.error(
              sourcePath,
              PageErrorKind.Duplicate,
              s"$sourcePath collides with ${existing.path}"
            )
            None
    else
      registry.get(path.html) match
        case Some(existing) =>
          site.error(
            sourcePath,
            PageErrorKind.Duplicate,
            s"$sourcePath collides with ${existing.path}"
          )
          None
        case None =>
          Some((SimpleMarkupPage(site, path.html), true))

private[publish] object PageScanner:
  private[publish] final class ForMarkup(
    val markup: Path,
    val standAloneFrontMatter: Option[Path],
    val passThrough: Boolean = false,
    val storeProse: Option[(Path, Markup)] = None
  )

  private[publish] final case class ForName(
    markup: Option[ForMarkup],
    assets: List[Path]
  )
