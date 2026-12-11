package org.podval.tools.publish.page

import org.podval.store.{Store, Stores}
import org.podval.tools.publish.markup
import org.podval.tools.publish.markup.{AssetRef, EntityKind, HtmlMarkup, PageErrorKind, PageErrorReporter, TeiMarkup}
import org.podval.tools.publish.path.{Href, LinkTarget, Path, PathMatch}
import org.podval.tools.publish.site.{Pages, Site}
import org.podval.tools.publish.util.Strings
import org.podval.xml.Xml
import java.nio.ByteBuffer
import java.nio.charset.{CharacterCodingException, CodingErrorAction, StandardCharsets}

private[publish] final class PageResolver(
  site: Site,
  registry: PageRegistry,
  sitePages: Pages,
  siteStoreOption: () => Option[Stores[Store]]
):
  // Entity refs (`persName` / `placeName` / `orgName` `@ref`) look up (kind, filename)
  // and do not title-walk.
  private[publish] def find(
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

  private[publish] def findExact(path: Path): Option[Page] =
    registry.get(path).orElse(if path.extension.isEmpty then registry.get(path.html) else None)

  private def findWalk(path: Path, mode: PathMatch): Option[Page] =
    registry.pages.flatMap(page => is(page, path, mode)).headOption

  // `/short/child` is `child` under the page that permalink/alias `short` names, when that
  // page is a directory or a TEI `store`/`collection`. Exact `/short` is the target itself.
  // A different extension on that stem (`/search.json` next to the `/search` page) is another file.
  // Does not recurse through `find` (the expanded path still starts with the alias prefix).
  private[publish] def findViaAlias(path: Path): Option[Page] =
    val segments: Seq[String] = path.path
    if segments.isEmpty then None
    else
      (segments.length until 0 by -1)
        .flatMap: prefixLen =>
          registry.aliasByPrefix.get(segments.take(prefixLen)).flatMap: alias =>
            val remainder: Seq[String] = segments.drop(prefixLen)
            if remainder.isEmpty then Option.when(namesAliasedPage(path, alias.real))(alias.real)
            else findUnderAliased(alias.real, remainder, path.extension)
        .headOption

  // Extensionless `/search` and `/search.html` name the page. `/search.json` does not.
  private def namesAliasedPage(request: Path, real: Page): Boolean =
    request.extension.isEmpty || request.extension == real.path.extension

  private[publish] def aliasDirectory(page: Page): Option[Seq[String]] =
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
          val exact: Option[Page] = findExact(joined)
          if extension.exists(_ != HtmlMarkup.extension) then exact
          else
            exact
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
          .flatMap(sitePages.facsimilePage)
      case _ => None

  private def findBySourceUnder(real: Page, remainder: Seq[String]): Option[Page] =
    real.sourcePath.flatMap: source =>
      val want: Seq[String] = source.indexedDirectory ++ remainder
      registry.pages.find(_.sourcePath.exists(_.path == want))

  private[publish] def findViaStoreTree(request: Path): Option[Page] =
    // A published sibling (`P.xml`, `P.pdf`) is that file. Only an extensionless URL or `.html` names the page.
    if request.extension.exists(_ != HtmlMarkup.extension) then None
    else
      val segs: Seq[String] = request.withoutHtml.path
      if segs.isEmpty then None
      else
        val url: String = "/" + segs.mkString("/")
        StoreTree.resolveRoots(registry.pages, siteStoreOption()).iterator
          .map(tree => StoreTree.pageAt(tree, url))
          .collectFirst { case Some(page) => page }

  /** Map an inbound URL onto the written file path (Worker / local `serve()`).
    * Collection-alias prefix, collector `/alias/facsimile/P`, then store-tree `resolve`
    * (optional By hops) from each root TEI store and `entityLists` tree. */
  private[publish] def rewriteRequest(request: Path): Option[Path] =
    findViaAlias(request).map(_.real.path)
      .orElse(findViaStoreTree(request).map(_.real.path))

  private var entityByKindAndId: Map[(EntityKind, String), Page] = Map.empty

  private[publish] def indexEntities(): Unit =
    val grouped: Map[(EntityKind, String), List[Page]] = registry.pages.flatMap: page =>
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
            PageErrorKind.Duplicate,
            s"duplicate ${kind.element} entity '$id'"
          )
        None

  private def findEntity(path: Path, entityKind: EntityKind): Option[Page] =
    if path.extension.nonEmpty || path.path.size != 1 then None
    else entityByKindAndId.get((entityKind, path.fileName))

  private[publish] def resolve(
    ref: String,
    kind: Option[EntityKind],
    from: Page,
    containing: Option[Path] = None
  ): Option[ResolvedLink] =
    val (pathStringRaw: String, fragmentStr: Option[String]) = Strings.splitFirst(ref, '#')
    val pathString: String = pathStringRaw.trim
    val href: Href = Href.parse(pathString)
    // Extension is read before decode, so `file%2emd` stays extensionless.
    val markdownFile: Boolean =
      !pathString.contains("://") &&
        !pathString.startsWith("//") &&
        href.extension.exists(ext => ext == "md" || ext == "markdown")

    val to: Option[Page] =
      if markdownFile then
        val decoded: String =
          def nibble(c: Char): Int =
            if c >= '0' && c <= '9' then c - '0'
            else if c >= 'A' && c <= 'F' then c - 'A' + 10
            else if c >= 'a' && c <= 'f' then c - 'a' + 10
            else -1
          val out: StringBuilder = new StringBuilder
          var rest: String = pathString
          while rest.nonEmpty do
            if rest.head != '%' then
              val (plain: String, after: String) = rest.span(_ != '%')
              out.append(plain)
              rest = after
            else
              val encoded: StringBuilder = new StringBuilder
              var bytes: List[Byte] = Nil
              var scanning: Boolean = true
              while scanning do
                val token: String = rest.take(3)
                val pair: String = token.drop(1)
                val high: Int = pair.headOption.fold(-1)(nibble)
                val low: Int = pair.drop(1).headOption.fold(-1)(nibble)
                if token.length == 3 && high >= 0 && low >= 0 then
                  bytes = ((high << 4) | low).toByte :: bytes
                  encoded.append(token)
                  rest = rest.drop(3)
                  scanning = rest.nonEmpty && rest.head == '%'
                else scanning = false
              if bytes.isEmpty then
                out.append('%')
                rest = rest.drop(1)
              else
                val text: Option[String] =
                  try
                    val decoder = StandardCharsets.UTF_8.newDecoder()
                    decoder.onMalformedInput(CodingErrorAction.REPORT)
                    decoder.onUnmappableCharacter(CodingErrorAction.REPORT)
                    Some(decoder.decode(ByteBuffer.wrap(bytes.reverse.toArray)).toString)
                  catch
                    // A byte sequence that is not UTF-8 stays the original escapes.
                    case _: CharacterCodingException => None
                text match
                  case Some(value) => out.append(value)
                  case None => out.append(encoded)
          out.toString
        val parsed: Href = Href.parse(decoded)
        if parsed.absolute then
          registry.findBySource(Path(Path.normalize(parsed.segments), parsed.extension))
        else containing.orElse(from.sourcePath) match
          case None => None
          case Some(file) =>
            val base: Seq[String] = file.path.init
            val joined: Path = Path(Path.normalize(base ++ parsed.segments), parsed.extension)
            registry.findBySource(joined).orElse:
              val rooted: Path = Path(Path.normalize(parsed.segments), parsed.extension)
              registry.findBySource(rooted).orElse:
                if parsed.segments.length != 1 then None
                else
                  // One pass over pages. Index by file name if unresolved bare names show up in generation time.
                  registry.pages.flatMap(_.sourcePath).filter(source =>
                    source.fileName == parsed.name && source.extension == parsed.extension
                  ).minByOption(source =>
                    val folderRank: Int = if source.path.init == base then 0 else 1
                    (folderRank, source.path.length, source.configSpelling)
                  ).flatMap(registry.findBySource)
      else
        val path: Path =
          if pathString.isEmpty then Path.root
          else if href.absolute || href.relativeFile then from.path.resolveFrom(href)
          else href.path
        if pathString.isEmpty then Some(from)
        else find(path, href.findMode, kind)

    to.map: to =>
      val fragment: Option[markup.Link.ToFragment] =
        fragmentStr.map(_.trim).filter(_.nonEmpty).flatMap: raw =>
          val content: Option[PageContent] = to.real.content
          val resolved: Option[markup.Link.ToFragment] =
            content.flatMap(pageContent =>
              markup.Link.resolveFragment(pageContent.blocks, pageContent.toc, pageContent.ids, raw)
            )
          // A generated page has no authored ids, except where the file supplies them.
          // The year index, a name-list page, and a catalog that inlines one list keep
          // the generated ids even when a file is rendered above that list.
          val generated: Boolean = content.isEmpty || to.real.keepUnauthoredFragment
          resolved.orElse(Option.when(generated)(markup.Link.ToId(raw)))

      ResolvedLink(
        page = to,
        isIntrapage = from == to,
        fragment = fragment
      )

  private[publish] def resolveAsset(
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
        val classified: LinkTarget = from.site.classifyLink(pathString, errorReporter)
        if !classified.internal then stripped
        else
          val carried: Href = classified match
            case LinkTarget.Site(href) => href
            case LinkTarget.Unparsed(href) => href
            case LinkTarget.SameHost(_) | LinkTarget.OffSite(_) =>
              throw IllegalStateException("Defect: internal link has no href")
          val (pathOnly, query) = pathString.span(_ != '?')
          val href: Href = if query.isEmpty then carried else Href.parse(pathOnly)
          if !href.asset then stripped
          else lookupAsset(href, pathOnly, from, isWiki) match
            case None =>
              if reportMissing then
                errorReporter.error(PageErrorKind.MissingAsset, s"missing asset '$ref'")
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
        sitePages.findByFileName(href.name, href.extension) match
          case Seq(one) => Some(one)
          case _ => None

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
