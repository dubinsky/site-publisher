package org.podval.tools.publish.page

import org.podval.metadata.{Language, Name, TermCatalog}
import org.podval.store.Selector
import org.podval.tools.publish.markup.{LanguageCode, Messages, PageErrorReporter, TeiMarkup}
import org.podval.tools.publish.util.{Date, Icon, IdGenerator}
import org.podval.xml.{Xml, XmlAttribute, XmlElement}
import org.podval.xml.dsl.{*, given}
import java.util.Locale

object PageHeader:
  def of(page: MarkupPage): Xml.Element = of(page, page)

  def of(page: MarkupPage, rendered: MarkupPage): Xml.Element =
    if isCollector(page) then collectorPageHeader(page, rendered) else pageHeader(page, rendered)

  /** Citable subject: a TEI document, a collection, a name page, or a site note.
    * Home and collection-document exclusions apply only to notes. The rendered page is `showsCitation`. */
  private[publish] def offersCitation(page: MarkupPage): Boolean =
    page.doc.exists(_.publishesTei) ||
      page.store.exists(_.isCollection) ||
      page.doc.exists(_.entityKind.isDefined) ||
      isSiteNote(page)

  private def isSiteNote(page: MarkupPage): Boolean =
    page.doc.exists(_.asMarkup.isDefined) &&
      !page.hasSyntheticContent &&
      !page.isPost &&
      !page.isDirectory &&
      !isConfiguredHome(page) &&
      !StoreTree.isCollectionDocument(page) &&
      page.frontMatter.citation

  // The page `config.home` resolves to. Not `Seo.isHome` (the generated index path).
  private def isConfiguredHome(page: MarkupPage): Boolean =
    page.site.pages.configuredHome.exists(_.path == page.path)

  /** This page, or the document / source page when the rendered page is a facsimile or a chunk. */
  private[publish] def citationSubject(rendered: MarkupPage): Option[MarkupPage] =
    rendered match
      case facsimile: FacsimilePage =>
        Option.when(offersCitation(facsimile.document))(facsimile.document)
      case chunk: ChunkedMarkupPage =>
        Option.when(offersCitation(chunk.markupPage))(chunk.markupPage)
      case other =>
        Option.when(offersCitation(other))(other)

  /** Subject exists, and the page being rendered is not the configured home. */
  private[publish] def showsCitation(rendered: MarkupPage): Boolean =
    !isConfiguredHome(rendered) && citationSubject(rendered).isDefined

  private def isCollector(page: Page): Boolean =
    page.store.isDefined ||
      page.isEntityList ||
      (StoreTree.ancestors(page).nonEmpty && !page.doc.exists(_.isMarkupProse))

  def pageHeader(page: MarkupPage): Xml.Element = pageHeader(page, page)

  def pageHeader(page: MarkupPage, rendered: MarkupPage): Xml.Element =
    val links: Seq[Xml.Node] = documentLinks(page, rendered)
    val pathSpan: Xml.Element = pagePath(page)
    // An empty ancestor path still has to carry the buttons. Omit the empty span, not the bar.
    val path: Xml.Node =
      if links.isEmpty then pathSpan
      else
        val crumbs: Seq[Xml.Node] =
          if pathSpan.getChildren.isEmpty then Seq.empty else Seq(pathSpan)
        pathBar(crumbs, links)
    page.withInterfaceLang(header(className := "page-header",
      path,
      page.withDocumentLang(h1(className := "page-title", page.title)),
      Option.when(!page.hasSyntheticContent)(articleMeta(page))
    ))

  private def pagePath(page: Page): Xml.Element =
    def parents(page: Page): Seq[Page] = page.parent match
      case None => Seq.empty
      case Some(parent) => parents(parent) :+ parent

    val pathFull: Seq[Page] = parents(page)
    val path: Seq[Page] = if pathFull.isEmpty then pathFull else pathFull.tail
    span(
      className := "page-path",
      path.flatMap(page => Seq(pagePathSep, page.ref(withIcon = false)))
    )

  private def articleMeta(page: MarkupPage): Xml.Element =
    given Language.Spec = page.site.languageSpec
    div(className := "page-meta",
      join(
        join(
          join(
            join(
              timeHtml(
                Option.when(page.dateModified.nonEmpty)(Messages.text("meta.published")),
                page.date,
                "page-published",
                page.site.language.locale
              ),
              "•",
              timeHtml(
                Some(Messages.text("meta.updated")),
                page.dateModified,
                "page-modified",
                page.site.language.locale
              )
            ),
            "•",
            page.author.fold(Seq.empty): author =>
              Seq(
                span(className := "page-authors",
                  span(className := "page-author", author)
                )
              )
          ),
          "|",
          page.tags.map(page.site.tags.tagRef)
        ),
        "|",
        page.site.categories.chips(page)
      )
    )

  private def join(left: Seq[Xml.Element], text: String, right: Seq[Xml.Element]): Seq[Xml.Element] =
    if left.nonEmpty && right.nonEmpty
    then left ++ Seq(span(className := "bullet-divider", text)) ++ right
    else left ++ right

  private def timeHtml(label: Option[String], date: Option[Date], cls: String, locale: Locale): Seq[Xml.Element] =
    date.fold(Seq.empty): date =>
      label.fold(Seq.empty)(label => Seq(span(className := "meta-label", label))) ++
        Seq(time(className := cls, datetime := date.toString, date.toShortString(locale)))

  def collectorPageHeader(page: MarkupPage): Xml.Element = collectorPageHeader(page, page)

  def collectorPageHeader(page: MarkupPage, rendered: MarkupPage): Xml.Element =
    collectorHeaderXml(page, rendered)

  /** Ancestors are one short path. This node's `<l>` keeps the long title.
    * A `document` axis label is omitted; other `by` labels stay. The listing is in the body.
    * One root store is left off descendant paths. A collection document with no title puts its
    * crumb on that path instead of a second line. */
  private def collectorHeaderXml(page: MarkupPage, rendered: MarkupPage): Xml.Element =
    given Language.Spec = page.site.languageSpec
    val untitledDocument: Boolean = StoreTree.isCollectionDocument(page) && !hasBibliographicTitle(page)
    val tipIds: IdGenerator = IdGenerator("_page_header_tip")
    val head: Seq[Xml.Node] = if untitledDocument then Seq.empty else Seq(currentHead(page, tipIds))
    val index: Option[StoreContent] = page.store
    val description: Xml.Nodes = index.flatMap(_.description).toSeq.map: xml =>
      withDocumentLangIfBare(page, resolvedFragment(page, xml, tipIds))
    val body: Xml.Nodes = index.flatMap(_.body).fold(Seq.empty[Xml.Node]): bodyEl =>
      documentLangGroup(page, resolvedFragment(page, bodyEl, tipIds).getChildren, block = true)
    val byLabel: Xml.Nodes =
      // `By("name")` on a list page is the member hop. The heading is the list title.
      if page.isEntityList then Seq.empty
      else StoreTree.by(page).filterNot(_.selector.names.hasName("document")).toSeq.map: by =>
        Xml.element("l").addClass("store-by").setText(
          s"${selectorDisplayName(by.selector, page.site.languageSpec)}:"
        )
    val table: Xml.Nodes = DocumentHeaderTable.of(page).toSeq
    val crumbs: Seq[Xml.Node] = ancestorPath(
      ArchivePath.visibleAncestors(page),
      current = Option.when(untitledDocument)(ArchivePath.crumbLabel(page))
    ).toSeq
    val links: Seq[Xml.Node] = documentLinks(page, rendered)
    val bar: Seq[Xml.Node] =
      if crumbs.isEmpty && links.isEmpty then Seq.empty else Seq(pathBar(crumbs, links))
    page.withInterfaceLang(TeiMarkup.finishFootnotes(
      Xml.element("header").addClass("store-header").setChildren(
        bar ++
          head ++
          table ++
          description ++
          body ++
          byLabel
      ),
      page.source.getOrElse(PageErrorReporter.Silent)
    ))

  /** One wrapping line. A store with `ref` and `plural="yes"` uses the sentence-cased lexicon plural.
    * A nameless store whose file name is a selector id does not.
    * `current` is the document itself: not a link, `aria-current="page"`. */
  private def ancestorPath(pages: Seq[Page], current: Option[String])(using Language.Spec): Option[Xml.Element] =
    val linked: Seq[Xml.Node] = NodeJoin.nodes(pages.map(ancestorCrumb), pathSep)
    val crumbs: Seq[Xml.Node] = current match
      case None => linked
      case Some(label) =>
        val node: Xml.Element =
          span(className := "store-path-current", aria("current") := "page", label)
        if linked.isEmpty then Seq(node) else linked ++ Seq(pathSep, node)
    Option.when(crumbs.nonEmpty)(nav(className := "store-path", aria("label") := Messages.text("nav.path"), crumbs))

  /** Nonempty `titleStmt/title`, or a markup or front-matter title. The file name is not a title. */
  private def hasBibliographicTitle(page: Page): Boolean =
    page.content.exists: content =>
      content.title.exists(_.getText.trim.nonEmpty) ||
        content.frontMatter.title.exists(_.trim.nonEmpty)

  private def pathSep: Xml.Element =
    Xml.element(XmlElement.Span).addClass("store-path-sep").set("aria-hidden", "true").setText("/")

  private def pagePathSep: Xml.Element =
    Xml.element(XmlElement.Span).set("aria-hidden", "true").setText("/")

  private def ancestorCrumb(page: Page): Xml.Element =
    NamedWindows.setXmlTarget(
      Xml.element(XmlElement.A).setHref(page.publicHref()).setText(ArchivePath.crumbLabel(page)),
      page
    )

  private def currentHead(page: MarkupPage, tipIds: IdGenerator): Xml.Element =
    page.storeProseTitle match
      case Some(text) =>
        Xml.element("l").setChildren(
          documentLangGroup(page, Seq(Xml.text(text)), block = false)
        ).addClass("store-current")
      case None =>
        val named: Option[StoreName] = StoreTree.storeName(page)
        val nameFromTree: Option[Xml.Element] = named.flatMap: item =>
          val names = page.names
          names.find(page.site.languageSpec).orElse(names.names.headOption).map: found =>
            storeNameXml(found, item.lexicon)
        val name: Xml.Nodes = nameFromTree.fold(Seq(Xml.text(ArchivePath.pageDisplayName(page))))(n => Seq(n))
        val titleNodes: Xml.Nodes =
          if named.exists(item => item.label == item.lexicon) then Seq.empty else storeTitleInner(page, tipIds)
        headingLine(
          selector = ArchivePath.selectorName(page),
          name = name,
          title = titleNodes,
          spec = page.site.languageSpec,
          terms = page.site.terms
        ).addClass("store-current")

  private def headingLine(
    selector: Option[String],
    name: Xml.Nodes,
    title: Xml.Nodes,
    spec: Language.Spec,
    terms: TermCatalog
  ): Xml.Element =
    val sel: Xml.Nodes = selector.fold(Seq.empty[Xml.Node]): id =>
      Seq(Xml.text(terms.word(id)(using spec)), Xml.text(" "))
    val colon: Xml.Nodes =
      if name.nonEmpty && title.nonEmpty then Seq(Xml.text(": ")) else Seq.empty
    Xml.element("l").setChildren(sel ++ name ++ colon ++ title)

  def selectorDisplayName(selector: Selector, spec: Language.Spec): String =
    selector.toLanguageString(using spec)

  private def storeTitleInner(page: MarkupPage, tipIds: IdGenerator): Xml.Nodes =
    page.store.flatMap(_.title).fold(Seq.empty[Xml.Node]): title =>
      // `getChildren` drops `lang` that `copyContentLang` set on the title element.
      documentLangGroup(page, resolvedFragment(page, title, tipIds).getChildren, block = false)

  /** One element, so the selector word on `l.store-current` stays the interface language. */
  private def documentLangGroup(page: MarkupPage, nodes: Xml.Nodes, block: Boolean): Xml.Nodes =
    if !page.languagesDiffer || nodes.isEmpty then nodes
    else
      val wrapper: Xml.Element =
        if block then Xml.element(XmlElement.Div) else Xml.element(XmlElement.Span)
      Seq(wrapper.set(XmlAttribute.Lang, page.lang).set("dir", page.languageCode.direction).setChildren(nodes))

  private def withDocumentLangIfBare(page: MarkupPage, element: Xml.Element): Xml.Element =
    if page.languagesDiffer && element.getNonEmpty(XmlAttribute.Lang).isEmpty
    then page.withDocumentLang(element)
    else element

  def resolvedFragment(
    page: Page,
    xml: Xml.Element,
    tipIds: IdGenerator = IdGenerator("_frag_tip")
  ): Xml.Element =
    val converted: Xml.Element = TeiMarkup.convertFragment(
      xml,
      page.source.getOrElse(PageErrorReporter.Silent),
      tipIds
    )
    page.content.fold(converted)(_.resolveConverted(converted))

  private def storeNameXml(name: Name, text: String): Xml.Element =
    var result: Xml.Element = Xml.element(XmlElement.Span).addClass("store-name").setText(text)
    name.languageSpec.language.foreach: lang =>
      val code: LanguageCode = LanguageCode.catalog(lang)
      result = result.set(XmlAttribute.Lang, lang.name).set("dir", code.direction)
    result

  /** Crumbs on the left. GitHub and Cite on the right. */
  private def pathBar(crumbs: Seq[Xml.Node], links: Seq[Xml.Node]): Xml.Element =
    div(className := "store-path-bar", crumbs ++ links)

  /** Path-bar slot or a non-synthetic page. Not every file that has a source. */
  private def showsUtilities(page: MarkupPage): Boolean =
    page.doc.exists(_.publishesTei) || isCollector(page) || !page.hasSyntheticContent

  /** GitHub, then Cite when this row carries it. The citation text is not shown. */
  private def documentLinks(page: MarkupPage, rendered: MarkupPage): Seq[Xml.Node] =
    val github: Option[Xml.Element] =
      if showsUtilities(page) then sourceLink(page) else None
    val cite: Seq[Xml.Element] =
      if showsCitation(rendered) && showsUtilities(page) then Seq(copyButton(page))
      else Seq.empty
    val items: Seq[Xml.Element] = facsimileCue(page, rendered).toSeq ++ github.toSeq ++ cite
    if items.isEmpty then Seq.empty
    else Seq(p(className := "document-links", intersperse(items)))

  /** The viewer, in words. Below the aside breakpoint there is no pane, and the page-break marks and the
    * collapsed menu icon are small. The viewer itself does not offer a link to itself. */
  private def facsimileCue(page: MarkupPage, rendered: MarkupPage): Option[Xml.Element] =
    rendered match
      case _: FacsimilePage => None
      case _ =>
        page.site.pages.facsimilePage(page).map: viewer =>
          val label: String = page.site.terms.heading("facsimile")(using page.site.languageSpec)
          a(
            className := "facsimile-cue",
            href := viewer.publicHref(),
            attr("target") := NamedWindows.targetAttr(viewer).getOrElse(FacsimilePages.facsimileTarget),
            Icon.images.html(ariaHidden = true),
            span(className := "facsimile-cue-label", label)
          )

  private def intersperse(links: Seq[Xml.Element]): Seq[Xml.Node] =
    NodeJoin.nodes(links.map(link => link: Xml.Node), span(className := "bullet-divider", "·"))

  private def sourceLink(page: Page): Option[Xml.Element] =
    page.sourcePath.flatMap(page.site.git.blobUrl).map: url =>
      given Language.Spec = page.site.languageSpec
      val tip: String = Messages.text("meta.githubTip")
      a(
        className := "source-link",
        href := url,
        titleAttr := tip,
        aria("label") := tip,
        Icon.brand("github").html(ariaHidden = true)
      )

  private def copyButton(page: MarkupPage): Xml.Element =
    given Language.Spec = page.site.languageSpec
    button(
      className := "citation-copy",
      `type` := "button",
      titleAttr := Messages.text("meta.citeTip"),
      attr("data-citation") := clipboardCitation(page),
      Messages.text("meta.cite")
    )

  /** Clipboard text. Not rendered. No access date.
    * The tail is `commitBlobUrl` of `Git.head` (`commit.getName`, the full object id).
    * It is not `Git.modificationDate` and not the branch-tip icon URL. */
  private def clipboardCitation(page: Page): String =
    val sentence: String = CitationSentence.of(page)
    val file: Option[String] = page.sourcePath.flatMap(page.site.git.commitBlobUrl)
    if sentence.nonEmpty && file.nonEmpty then s"$sentence ${file.get}"
    else if sentence.nonEmpty then sentence
    else file.getOrElse("")

  private[page] def nonEmptyText(element: Xml.Element): Option[String] =
    Option(element.getText).map(_.trim).filter(_.nonEmpty)

  private[page] def plainText(elements: Seq[Xml.Element]): String =
    elements.flatMap(nonEmptyText).mkString(", ")
