package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.markup
import org.podval.tools.publish.markup.{Bibliography, BibliographyItem, Citation, DocumentHeader, EntityKind, Footnote,
  FrontMatter, GeneratedIds, Glossary, Ids, LanguageCode, PageErrorKind, PageErrorReporter, Pb, Section, TableScroll,
  Tip, Toc, Transclusion, Video, WikiBlock, WikiBlocks, WikiLink}
import org.podval.tools.publish.path.UrlPath
import org.podval.tools.publish.util.IdGenerator
import org.podval.xml.{Xml, XmlElement}
import java.io.File

/** Prepared once per document (`PageContent.apply`); resolved per chunk in `markupContent`. */
object PageContent:
  def apply(
    source: PageSource,
    frontMatter: FrontMatter,
    xml: Xml.Element,
    firstReading: Boolean
  ): PageContent =
    storeCascade(
      source,
      frontMatter,
      xmlLang = DocumentHeader.textXmlLang(xml),
      bare = DocumentHeader.textBareLang(xml),
      teiRoot = xml.isNamed("TEI")
    )
    val (title: Option[Xml.Element], doc: Content) = Content.parse(source, xml, firstReading)

    (frontMatter.title, title) match
      case (Some(frontMatterTitle), Some(contentTitle))
        if frontMatterTitle.trim != contentTitle.getText.trim =>
        source.error(
          PageErrorKind.AmbiguousTitle,
          s"title from front matter ('$frontMatterTitle') differs from content title ('${contentTitle.getText}')"
        )
      case _ =>

    new PageContent(
      source = source,
      frontMatter = frontMatter,
      title = title,
      doc = doc
    )

  def malformed(source: PageSource, frontMatter: FrontMatter): PageContent =
    storeCascade(source, frontMatter, xmlLang = None, bare = None, teiRoot = false)
    new PageContent(
      source = source,
      frontMatter = frontMatter,
      title = None,
      doc = new MalformedContent
    )

  /** One cascade: TEI `text/@xml:lang`, else the filename suffix, else a site-root language
    * directory, else front matter, else the site code. `lang` returns this stored code.
    */
  private def storeCascade(
    source: PageSource,
    frontMatter: FrontMatter,
    xmlLang: Option[LanguageCode],
    bare: Option[LanguageCode],
    teiRoot: Boolean
  ): Unit =
    val suffix: Option[LanguageCode] = Alternates.suffixLanguage(source.sourcePath)
    val directory: Option[LanguageCode] =
      Alternates.alternateDirectoryLanguage(source.sourcePath).map(LanguageCode.catalog)
    val front: Option[LanguageCode] = frontMatter.lang
    val fileLang: Option[LanguageCode] = xmlLang.orElse(suffix).orElse(directory).orElse(front)
    source.setFileLanguage(fileLang)
    val siteCode: LanguageCode =
      source.page.site.language.code.getOrElse(LanguageCode.catalog(Language.English))
    source.setDocumentLanguage(fileLang.getOrElse(siteCode))
    // Signals on this file only. The site language is not one.
    // A missing `text/@xml:lang` counts only for a TEI root, and only when a suffix or language directory is present.
    // Suffix is listed before the directory.
    val codes: Seq[LanguageCode] = (xmlLang.toSeq ++ Seq(bare, front, suffix, directory).flatten).distinctBy(_.code)
    val missing: Boolean = teiRoot && xmlLang.isEmpty && suffix.orElse(directory).isDefined
    val signals: Seq[String] = (if missing then Seq("missing") else Seq.empty) ++ codes.map(_.code)
    if signals.length > 1 then
      source.markLanguageDisagreement()
      source.error(
        PageErrorKind.FileName,
        s"Wrong language in ${source.sourcePath.fileName}: ${signals.mkString(" != ")}"
      )

  private[page] def prepareAuthored(
    source: PageSource,
    xmlProcessed: Xml.Element
  ): Content.Prepared =
    // Prepare to calculate Toc and backlinks.
    // Footnote *links* stay in the tree; bodies are harvested then stripped.
    val ids: IdGenerator = IdGenerator("_generated_id")
    val prepared: Xml.Element = GeneratedIds.uniquify(
      xmlProcessed.transform(prepareElement(_, source, ids)),
      source
    )
    val (footnotes: Map[String, Footnote], stripped: Xml.Element) =
      try Footnote.harvest(prepared)
      catch case e: IllegalStateException =>
        throw IllegalStateException(s"${source.sourcePath}: ${e.getMessage}", e)
    val grouped: Xml.Element = Pb.groupRuns(stripped, source.interfaceChrome)

    val glossaryDefinitions: Map[String, Xml.Nodes] = Glossary.definitions(grouped)
    // Stores are not bound yet, so a TEI root keeps the direct teiHeader apart.
    // Footnote bodies are on `published`, so the with-header fold sees them too.
    var fromNotes: NodeFeatures = NodeFeatures.empty
    var footnoteGlossary: Boolean = false
    footnotes.values.foreach: footnote =>
      footnote.nodes.foreach: node =>
        node.asElement.foreach: element =>
          if Glossary.definitions(element).nonEmpty then footnoteGlossary = true
          fromNotes = fromNotes.union(NodeFeatures.scan(
            element,
            skipDirectHeader = false,
            recordCitations = true
          ))
    val published: NodeFeatures =
      NodeFeatures.scan(grouped, skipDirectHeader = true, recordCitations = true).union(fromNotes)
    val teiHeaderOnly: NodeFeatures =
      if !grouped.isNamed("TEI") then NodeFeatures.empty
      else NodeFeatures.fromElements(
        grouped.childrenNamed("teiHeader"),
        recordCitations = true
      )

    new Content.Prepared(
      xml = grouped,
      toc = Toc(grouped, source),
      ids = Ids(grouped),
      blocks = WikiBlocks(grouped, source),
      footnotes = footnotes,
      glossaryDefinitions = glossaryDefinitions,
      bibliographyDefinitions = BibliographyItem.definitions(grouped),
      localFeatures = LocalFeatures(
        glossary = glossaryDefinitions.nonEmpty || footnoteGlossary,
        published = published,
        teiHeaderOnly = teiHeaderOnly
      )
    )

  private def withInternalClass(element: Xml.Element, source: PageSource): Xml.Element =
    if element.isA && !Section.isPermalink(element) then
      element.getHref.fold(element): href =>
        if source.page.site.classifyLink(href, source).internal then
          element.add(markup.Link.InternalLinkClass)
        else element
    else element

  /** Section ids (before TOC), internal-link marks and ids (before backlinks), wiki embed. */
  private def prepareElement(
    element: Xml.Element,
    source: PageSource,
    ids: IdGenerator
  ): Xml.Element =
    // This has to happen before calculating Toc.
    var result: Xml.Element = Section.normalize(element, ids)

    // This has to happen before calculating backlinks.
    result = withInternalClass(result, source)

    // Only an internal link becomes a backlink, and a backlink needs the id of its link.
    if markup.Link.isInternal(result) && result.getId.isEmpty then
      result = result.setId(ids.generate())

    // Embed
    if result.isA && WikiLink.isTranscluded(result) then result.getHref.foreach: href =>
      WikiLink.embed(result, href, source).foreach: embedded =>
        result = embedded

    result

final class PageContent private(
  val source: PageSource,
  val frontMatter: FrontMatter,
  val title: Option[Xml.Element],
  val doc: Content
):
  def xml: Xml.Element = doc.xml
  def toc: Toc = doc.toc
  def ids: Ids = doc.ids
  def blocks: WikiBlocks = doc.blocks
  def footnotes: Map[String, Footnote] = doc.footnotes
  def glossaryDefinitions: Map[String, Xml.Nodes] = doc.glossaryDefinitions
  def bibliographyDefinitions: Map[String, Xml.Nodes] = doc.bibliographyDefinitions
  def localFeatures: LocalFeatures = doc.localFeatures

  // One walk per document. `Region.hostOf` used to rescan the tree for every transclusion.
  private lazy val hostRegionById: Map[String, Region] =
    xml.gatherWithContext(
      gatherElement = (element, context) =>
        element.getId.filter(_.nonEmpty).map: id =>
          val region: Region = context match
            case Some(ctx) if WikiBlock.is(ctx) =>
              Region.Block(ctx.getId.getOrElse(id))
            case Some(ctx) if markup.Section.is(ctx) =>
              Region.Section(ctx.getId.getOrElse(id))
            case _ =>
              Region.Preamble
          id -> region
      ,
      isContext = el => markup.Section.is(el) || WikiBlock.is(el)
    ).foldLeft(Map.empty[String, Region]): (acc, pair) =>
      if acc.contains(pair._1) then acc else acc.updated(pair._1, pair._2)

  private[page] def hostRegion(id: String): Region =
    hostRegionById.getOrElse(id, Region.Preamble)

  def authoredTitle: Option[String] =
    title.map(_.getText.trim).filter(_.nonEmpty)
      .orElse(frontMatter.title.map(_.trim).filter(_.nonEmpty))

  private val tips: Seq[Tip] = Seq(Glossary.tip, Footnote.tip, BibliographyItem.tip)

  def markupContent(
    sectionId: Option[String],
    isTerminal: Boolean
  ): Option[Xml.Element] =
    doc.markupBody(this, sectionId, isTerminal)

  private[page] def renderAuthored(
    authored: AuthoredContent,
    sectionId: Option[String],
    isTerminal: Boolean
  ): Xml.Element =
    val isChunked: Boolean = sectionId.isDefined || !isTerminal
    val footnoteRender: FootnoteRender =
      if isChunked then FootnoteRender.Chunk else FootnoteRender.FullPage

    val selected: Xml.Element = authored.selectedXml(
      toc.select(
        xml = xml,
        sectionId = sectionId,
        isTerminal = isTerminal
      ),
      source.page
    )

    val (transcluded: Xml.Element, extraFootnotes: Map[String, Footnote]) = TransclusionExpand.expand(
      selected,
      this,
      sectionId,
      isTerminal
    )
    val expanded: Xml.Element = source.page.site.queryBlock.expand(transcluded, this, report = !isChunked)

    val combined: Map[String, Footnote] = footnotes ++ extraFootnotes
    // Collector index and document header are page chrome, not layout tables.
    val isLayoutTable: Xml.Element => Boolean = element =>
      element.isElement(XmlElement.Table) &&
        !element.has(CollectionIndex.TableClass) &&
        !element.has(DocumentHeaderTable.DocumentHeaderClass)
    // Add bodies of the footnotes referenced in the selected XML.
    // Only a TEI document stamps the list. A chunk renders on this page, so `source.page` is the owner.
    val footnoteChrome: Option[(String, String)] =
      if source.page.doc.exists(_.publishesTei) then source.interfaceChrome else None
    val (scopeReport, emitLeftovers) = footnoteRender match
      case FootnoteRender.FullPage => (source: PageErrorReporter, true)
      case FootnoteRender.Chunk => (PageErrorReporter.Silent, false)
    val (emitted, tableGroups) = Footnote.numbered(
      expanded,
      combined,
      scopeReport,
      localTables = true,
      hostTree = Some(xml),
      hostFootnotes = footnotes,
      emitLeftovers = emitLeftovers,
      isLayoutTable = isLayoutTable
    )
    if footnoteRender == FootnoteRender.FullPage then
      Footnote.reportOrphans(combined, expanded, source)
    val withFootnotes: Xml.Element = Footnote.appendReferenced(
      expanded,
      emitted,
      emitLeftovers = emitLeftovers,
      chrome = footnoteChrome,
      isLayoutTable = isLayoutTable,
      tableGroups = tableGroups
    )

    // Resolve citations. A chunk does not report parse failures; the full page does.
    val citationReport: PageErrorReporter = footnoteRender match
      case FootnoteRender.FullPage => source
      case FootnoteRender.Chunk => PageErrorReporter.Silent
    val (withCitations: Xml.Element, unknownCitations: Seq[String]) =
      bibliography.resolve(withFootnotes, citationReport)
    // Report unknown citations on the full page only, not for chunks
    // (the cited keys may live on another chunk).
    if !isChunked then unknownCitations.foreach: label =>
      source.error(PageErrorKind.UnknownCitation, s"unknown citation '$label'")

    // A chunk does not report; the full page does. Silent has no interface chrome,
    // so a note without xml:lang would keep the document direction.
    val linkReport: PageErrorReporter = footnoteRender match
      case FootnoteRender.FullPage => source
      case FootnoteRender.Chunk => new PageErrorReporter:
        override def error(
          kind: PageErrorKind,
          message: String,
          cause: Option[Throwable] = None
        ): Unit = ()
        override def languageSpec: Language.Spec = source.languageSpec
        override def interfaceChrome: Option[(String, String)] = source.interfaceChrome

    val withLinks: Xml.Element = resolveLinks(
      withCitations,
      isChunked,
      attachTips = true,
      inCopy = false,
      combined = combined,
      emitted = emitted,
      report = linkReport,
      occurrences = Footnote.Occurrences()
    )

    val rendered: Xml.Element =
      Video.addPrintFallbacks(TableScroll.wrap(insertToc(withLinks, sectionId, isChunked), isLayoutTable))
    // Citeproc entry links exist only on this tree. Chunks repeat a slice of it.
    if !isChunked then source.page.site.externalLinks.check(rendered, source)
    rendered

  /** Resolve `a@href` in already-converted XML (collector header titles). */
  def resolveConverted(xml: Xml.Element): Xml.Element =
    val resolved: Xml.Element = resolveLinks(
      xml.transform(element => PageContent.withInternalClass(element, source), stopAtCode = false),
      isChunked = false,
      attachTips = false,
      inCopy = false,
      combined = footnotes,
      emitted = Map.empty[String, Footnote],
      report = source,
      occurrences = Footnote.Occurrences()
    )
    // Store title, abstract, body, and document-header cells never pass through `renderAuthored`.
    source.page.site.externalLinks.check(resolved, source)
    resolved

  private lazy val bibliography: Bibliography =
    val sourceFile: File = source.page.site.sourceFile(source.sourcePath)
    val documentDirectory: File = sourceFile.getParentFile
    (frontMatter.bibliography, frontMatter.csl) match
      case (Some(name), _) if !File(documentDirectory, name).isFile =>
        val detail: String = s"missing bibliography '$name'"
        if !source.page.site.errorLog.recorded(source.sourcePath, PageErrorKind.MissingBibliography, detail) then
          source.error(PageErrorKind.MissingBibliography, detail)
      case (None, Some(style)) =>
        val detail: String = s"missing bibliography file for csl '$style'"
        if !source.page.site.errorLog.recorded(source.sourcePath, PageErrorKind.MissingBibliography, detail) then
          source.error(PageErrorKind.MissingBibliography, detail)
      case _ => ()
    Bibliography.load(
      documentDirectory = documentDirectory,
      bibliography = frontMatter.bibliography,
      csl = frontMatter.csl,
      lang = Some(source.page.lang),
      localeContext = source.sourcePath.toString
    )

  private def insertToc(
    root: Xml.Element,
    sectionId: Option[String],
    isChunked: Boolean
  ): Xml.Element =
    var tocAdded: Boolean = false
    val fullPage: Option[FullMarkupPage] = source.page.asFullMarkupPage
    def tocHtml: Xml.Element =
      given Language.Spec = source.page.site.languageSpec
      val chunkDepth: Option[Int] =
        Option.when(isChunked)(fullPage.map(_.chunkDepth).getOrElse(FullMarkupPage.defaultChunkDepth))
      source.page.withDocumentLang(toc.html(
        sectionId = sectionId,
        tocDepth = fullPage.map(_.tocDepth).getOrElse(FullMarkupPage.defaultTocDepth),
        sectionHref = id =>
          UrlPath.encodeUrl(ChunkedMarkupPage.chunkName(toc, id, chunkDepth), Some(id))
      ))
    val withPlaceholder: Xml.Element = root.transform(element =>
      if tocAdded || !element.has(Toc.PlaceholderClass) then element else
        tocAdded = true
        tocHtml
    )
    if fullPage.exists(_.hasToc) && !tocAdded
    then withPlaceholder.setChildren(tocHtml +: withPlaceholder.getChildren)
    else withPlaceholder

  // Note: resolveLinks used to be a transform; this is after Grok did glossary tooltips.
  // attachTip wraps the <a> and tip as siblings in span.{prefix}-ref;
  // recurse only into the tip (attachTips = false) so definition links resolve
  // without nested tips.
  private def resolveLinks(
    element: Xml.Element,
    isChunked: Boolean,
    attachTips: Boolean,
    inCopy: Boolean,
    combined: Map[String, Footnote],
    emitted: Map[String, Footnote],
    report: PageErrorReporter,
    occurrences: Footnote.Occurrences
  ): Xml.Element =
    var result: Xml.Element = element

    val inThisCopy: Boolean = inCopy || Transclusion.isChrome(result)
    val skipCopy: Boolean = inThisCopy || WikiLink.isTranscluded(result)

    // Resolve internal links, including the ones in footnote bodies
    if !skipCopy && markup.Link.isInternal(result) then result.getHref.foreach: ref =>
      result = resolveInternalLink(result, ref, isChunked, attachTips)

    if !skipCopy then
      result = source.page.site.pages.resolveAsset(
        result,
        source.page,
        source,
        reportMissing = !isChunked
      )

    // Copies skip hover tips; src ids stay so backlinks from the host list still resolve.
    val occurrence: Int =
      if (attachTips || inThisCopy) && Footnote.isLink(result) then
        occurrences.next(Footnote.getCorrelationId(result))
      else 1
    result = Footnote.resolveLink(
      result,
      combined,
      emitted,
      attachTips,
      report,
      withId = attachTips || inThisCopy,
      occurrence = occurrence
    )

    if !skipCopy then
      result = FacsimilePages.resolveLink(result, source.page, isChunked)

    val isRef: Boolean = tips.exists(_.isRef(result))
    result.setChildren(result.getChildren.map(child =>
      child.asElement.fold(child): child =>
        if isRef && !tips.exists(_.isTip(child)) && !inThisCopy
        then child
        else resolveLinks(
          child,
          isChunked,
          attachTips && !tips.exists(_.isTip(child)) && !inThisCopy,
          inCopy = inThisCopy,
          combined = combined,
          emitted = emitted,
          report = report,
          occurrences = occurrences
        )
    ))

  private def resolveInternalLink(
    element: Xml.Element,
    ref: String,
    isChunked: Boolean,
    attachTips: Boolean
  ): Xml.Element =
    // The text node is the label and may be gone. `data-wiki-ref` is the key, not the label.
    val linkRef: String = element.get("data-wiki-ref").filter(_.nonEmpty).getOrElse(ref)
    val kind: Option[EntityKind] = EntityKind.forClass(element)
    source.page.site.pages.resolve(linkRef, kind, source.page, Some(source.sourcePath)) match
      case None =>
        // Report error for the full page only, not for chunks.
        if !isChunked then
          source.error(PageErrorKind.Unresolved, s"unresolved internal link '$linkRef' of kind $kind: $element")
        element.add(markup.Link.UnresolvedLinkClass)
      case Some(linkTo) =>
        if WikiLink.isTranscluded(element) then element
        else
          val href: String =
            if !isChunked || !linkTo.isIntrapage || linkTo.fragment.isEmpty then linkTo.url
            else
              source.page.asFullMarkupPage match
                case None => linkTo.url
                case Some(page) =>
                  val id: String = linkTo.fragment.get.id
                  val sectionId: Option[String] = ids.sectionOf(id)
                  UrlPath.encodeUrl(
                    ChunkedMarkupPage.chunkName(toc, sectionId, page.chunkDepth),
                    Some(id),
                    linkTo.query
                  )

          var result: Xml.Element = element.setHref(href)
          if !linkTo.isIntrapage then
            result = NamedWindows.setXmlTarget(result, linkTo.page)
          if result.getText == WikiLink.linkText(element, linkRef) then
            result = result.setText(WikiLink.linkText(element, linkTo.title))
          if attachTips then
            val chrome: Option[(String, String)] = linkTo.page match
              case markup: MarkupPage => Tip.chrome(markup.languageCode, source.page.languageCode)
              case _ => None
            glossaryTip(linkTo) match
              case Some(definition) =>
                result = Glossary.tip.attachTip(result, definition, chrome)
              case None =>
                bibliographyTip(linkTo).foreach: definition =>
                  result = result.add(Citation.CiteClass)
                  result = BibliographyItem.tip.attachTip(result, definition, chrome)
          result

  private def glossaryTip(linkTo: ResolvedLink): Option[Xml.Nodes] =
    definitionFrom(linkTo, _.glossaryDefinitions)

  private def bibliographyTip(linkTo: ResolvedLink): Option[Xml.Nodes] =
    definitionFrom(linkTo, _.bibliographyDefinitions)

  private def definitionFrom(
    linkTo: ResolvedLink,
    defs: PageContent => Map[String, Xml.Nodes]
  ): Option[Xml.Nodes] =
    linkTo.fragment.flatMap: fragment =>
      val from: Option[PageContent] = if linkTo.isIntrapage then Some(this) else linkTo.page.content
      from.flatMap(page => defs(page).get(fragment.id))
