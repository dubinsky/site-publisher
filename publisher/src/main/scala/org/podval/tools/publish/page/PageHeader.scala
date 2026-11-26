package org.podval.tools.publish.page

import org.podval.metadata.{Language, Name, Term, TermCatalog}
import org.podval.store.Selector
import org.podval.tools.publish.markup.{DocumentHeader, Footnote, PlainText, TeiMarkup}
import org.podval.tools.publish.site.{Messages, PageErrorReporter, Seo}
import org.podval.tools.publish.util.{Date, Icon}
import org.podval.xml.{Xml, XmlAttribute, XmlElement}
import org.podval.xml.dsl.{*, given}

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
      !isCollectionDocument(page) &&
      page.frontMatter.citation

  // The page `config.home` resolves to. Not `Seo.isHome` (the generated index path).
  private def isConfiguredHome(page: MarkupPage): Boolean =
    page.site.config.home.map(_.trim).filter(_.nonEmpty).exists: home =>
      page.site.pages.pageForSpec(home).exists(_.path == page.path)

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
    page.store.isDefined || page.isInstanceOf[EntityListPage] || collectorAncestors(page).nonEmpty

  def pageHeader(page: MarkupPage): Xml.Element = pageHeader(page, page)

  def pageHeader(page: MarkupPage, rendered: MarkupPage): Xml.Element =
    val links: Seq[Xml.Node] = documentLinks(page, rendered)
    val path: Xml.Node =
      if links.isEmpty then pagePath(page)
      else pathBar(Seq(pagePath(page)), links)
    page.withInterfaceLang(header(className := "page-header",
      path,
      page.withDocumentLang(h1(className := "page-title", page.title)),
      Option.when(!page.hasSyntheticContent)(articleMeta(page, rendered))
    ))

  private def pagePath(page: Page): Xml.Element =
    def parents(page: Page): Seq[Page] = page.parent match
      case None => Seq.empty
      case Some(parent) => parents(parent) :+ parent

    val pathFull: Seq[Page] = parents(page)
    val path: Seq[Page] = if pathFull.isEmpty then pathFull else pathFull.tail
    span(className := "page-path", path.map(page => span("/", page.ref(withIcon = false))))

  private def articleMeta(page: MarkupPage, rendered: MarkupPage): Xml.Element =
    given Language.Spec = page.site.languageSpec
    div(className := "page-meta",
      join(
        join(
          join(
            join(
              join(
                join(
                  timeHtml(Option.when(page.dateModified.nonEmpty)(Messages.text("meta.published")), page.date, "page-published"),
                  "•",
                  timeHtml(Some(Messages.text("meta.updated")), page.dateModified, "page-modified")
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
          ),
          "|",
          metaSourceLink(page)
        ),
        "|",
        metaCiteButton(page, rendered)
      )
    )

  private def join(left: Seq[Xml.Element], text: String, right: Seq[Xml.Element]): Seq[Xml.Element] =
    if left.nonEmpty && right.nonEmpty
    then left ++ Seq(span(className := "bullet-divider", text)) ++ right
    else left ++ right

  private def timeHtml(label: Option[String], date: Option[Date], cls: String): Seq[Xml.Element] =
    date.fold(Seq.empty): date =>
      label.fold(Seq.empty)(label => Seq(span(className := "meta-label", label))) ++
        Seq(time(className := cls, datetime := date.toString, date.toShortString))

  def collectorPageHeader(page: MarkupPage): Xml.Element = collectorPageHeader(page, page)

  def collectorPageHeader(page: MarkupPage, rendered: MarkupPage): Xml.Element =
    collectorHeaderXml(page, rendered)

  /** Ancestors are one short path. This node's `<l>` keeps the long title.
    * A `document` axis label is omitted; other `by` labels stay. The listing is in the body.
    * One root store is left off descendant paths. A collection document with no title puts its
    * crumb on that path instead of a second line. */
  private def collectorHeaderXml(page: MarkupPage, rendered: MarkupPage): Xml.Element =
    given Language.Spec = page.site.languageSpec
    val untitledDocument: Boolean = isCollectionDocument(page) && !hasBibliographicTitle(page)
    val head: Seq[Xml.Node] = if untitledDocument then Seq.empty else Seq(currentHead(page))
    val index: Option[StoreContent] = page.store
    val description: Xml.Nodes = index.flatMap(_.description).toSeq.map: xml =>
      withDocumentLangIfBare(page, resolvedFragment(page, xml))
    val body: Xml.Nodes = index.flatMap(_.body).fold(Seq.empty[Xml.Node]): bodyEl =>
      documentLangGroup(page, resolvedFragment(page, bodyEl).getChildren, block = true)
    val byLabel: Xml.Nodes =
      // `By("name")` on a list page is the member hop. The heading is the list title.
      if page.isInstanceOf[EntityListPage] then Seq.empty
      else StoreTree.by(page).filterNot(_.selector.names.hasName("document")).toSeq.map: by =>
        Xml.element("l").addClass("store-by").setText(
          s"${selectorDisplayName(by.selector, page.site.languageSpec)}:"
        )
    val table: Xml.Nodes = documentHeaderTable(page).toSeq
    val crumbs: Seq[Xml.Node] = ancestorPath(
      visibleAncestors(page),
      current = Option.when(untitledDocument)(crumbLabel(page))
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

  private[page] def collectorAncestors(page: Page): Seq[Page] =
    def loop(opt: Option[Page]): List[Page] = opt match
      case None => Nil
      case Some(parent) =>
        val rest: List[Page] = loop(parent.parent)
        if parent.store.isDefined then rest :+ parent else rest
    loop(page.parent)

  /** One wrapping line. A store with `ref` and `plural="yes"` uses the sentence-cased lexicon plural.
    * A nameless store whose file name is a selector id does not.
    * `current` is the document itself: not a link, `aria-current="page"`. */
  private def ancestorPath(pages: Seq[Page], current: Option[String])(using Language.Spec): Option[Xml.Element] =
    val linked: Seq[Xml.Node] = pages match
      case Seq() => Seq.empty
      case head +: tail =>
        ancestorCrumb(head) +: tail.flatMap(page => Seq(pathSep: Xml.Node, ancestorCrumb(page)))
    val crumbs: Seq[Xml.Node] = current match
      case None => linked
      case Some(label) =>
        val node: Xml.Element =
          span(className := "store-path-current", aria("current") := "page", label)
        if linked.isEmpty then Seq(node) else linked ++ Seq(pathSep, node)
    Option.when(crumbs.nonEmpty)(nav(className := "store-path", aria("label") := Messages.text("nav.path"), crumbs))

  /** Drop the ancestor that is the site's only root store. A second root puts the crumb back. */
  private[page] def visibleAncestors(page: Page): Seq[Page] =
    val ancestors: Seq[Page] = collectorAncestors(page)
    page.site.pages.pages.filter(StoreIndexes.isRootStore) match
      case Seq(root) => ancestors.filterNot(_.path == root.path)
      case _ => ancestors

  /** Nonempty `titleStmt/title`, or a markup or front-matter title. The file name is not a title. */
  private def hasBibliographicTitle(page: Page): Boolean =
    page.content.exists: content =>
      content.title.exists(_.getText.trim.nonEmpty) ||
        content.frontMatter.title.exists(_.trim.nonEmpty)

  private def pathSep: Xml.Element =
    Xml.element(XmlElement.Span).addClass("store-path-sep").set("aria-hidden", "true").setText("/")

  private def ancestorCrumb(page: Page): Xml.Element =
    NamedWindows.setXmlTarget(
      Xml.element(XmlElement.A).setHref(page.publishedPath.toString).setText(crumbLabel(page)),
      page
    )

  /** Same words as a breadcrumb step, joined the way the bar separates steps. */
  private[page] val archivePathJoin: String = " / "

  private[page] def joinCrumbs(pages: Seq[Page]): String =
    pages.map(crumbLabel).filter(_.nonEmpty).mkString(archivePathJoin)

  private[page] def appendArchivePath(path: String, next: String): String =
    if path.isEmpty then next else s"$path$archivePathJoin$next"

  private def crumbLabel(page: Page): String =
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

  private def currentHead(page: MarkupPage): Xml.Element =
    val nameFromTree: Option[Xml.Element] = page.store.flatMap: store =>
      val names = page.names
      names.find(page.site.languageSpec).orElse(names.names.headOption).map: found =>
        val shown: String =
          if store.ref.isDefined then page.site.languageSpec.language.get.sentenceCase(found.name)
          else found.name
        storeNameXml(found, shown)
    val name: Xml.Nodes = nameFromTree.fold(Seq(Xml.text(pageDisplayName(page))))(n => Seq(n))
    headingLine(
      selector = selectorName(page),
      name = name,
      title = storeTitleInner(page),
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

  /** `by/@selector` of the parent store, or `"document"` under a collection, or a parent
    * directory segment that is a known selector (`archive/` → archive/архив in the site language). */
  private[page] def selectorName(page: Page): Option[String] =
    // A catalog directory named `name` is not the list's selector.
    if page.isInstanceOf[EntityListPage] then None
    else page.parent.flatMap: parent =>
      val parentIndex: Option[StoreContent] = parent.store
      StoreTree.by(parent).map(_.selector.id)
        .orElse:
          Option.when(
            parentIndex.exists(_.isCollection) && page.store.isEmpty
          )("document")
        .orElse(directorySelector(parent))

  private def directorySelector(parent: Page): Option[String] =
    val segment: String =
      if parent.isDirectory && parent.path.path.length > 1
      then parent.path.path.init.last
      else parent.path.fileName
    parent.site.terms.forName(segment).map(_.id)

  def selectorDisplayName(selector: Selector, spec: Language.Spec): String =
    selector.toLanguageString(using spec)

  private[page] def pageDisplayName(page: Page): String =
    page.store match
      case Some(store) =>
        val raw: String = page.names.doFind(page.site.languageSpec).name
        if store.ref.isDefined then page.site.languageSpec.language.get.sentenceCase(raw) else raw
      case None =>
        page match
          case _: EntityListPage => page.title
          case _ => page.titleFromPath

  private def storeTitleInner(page: MarkupPage): Xml.Nodes =
    page.store.flatMap(_.title).fold(Seq.empty[Xml.Node]): title =>
      // `getChildren` drops `lang` that `copyContentLang` set on the title element.
      documentLangGroup(page, resolvedFragment(page, title).getChildren, block = false)

  /** One element, so the selector word on `l.store-current` stays the interface language. */
  private def documentLangGroup(page: MarkupPage, nodes: Xml.Nodes, block: Boolean): Xml.Nodes =
    if !page.languagesDiffer || nodes.isEmpty then nodes
    else
      val wrapper: Xml.Element =
        if block then Xml.element(XmlElement.Div) else Xml.element(XmlElement.Span)
      Seq(wrapper.set(XmlAttribute.Lang, page.lang).setChildren(nodes))

  private def withDocumentLangIfBare(page: MarkupPage, element: Xml.Element): Xml.Element =
    if page.languagesDiffer && element.get(XmlAttribute.Lang).forall(_.trim.isEmpty)
    then element.set(XmlAttribute.Lang, page.lang)
    else element

  def resolvedFragment(page: Page, xml: Xml.Element): Xml.Element =
    val converted: Xml.Element = TeiMarkup.convertFragment(
      xml,
      page.source.getOrElse(PageErrorReporter.Silent)
    )
    page.content.fold(converted)(_.resolveConverted(converted))

  private def storeNameXml(name: Name, text: String): Xml.Element =
    var result: Xml.Element = Xml.element(XmlElement.Span).addClass("store-name").setText(text)
    name.languageSpec.language.foreach(lang => result = result.set(XmlAttribute.Lang, lang.name))
    result

  /** GitHub blob link in `page-meta` for a note or entity.
    * A TEI document and a collector page carry it in the utilities row instead. */
  private def metaSourceLink(page: MarkupPage): Seq[Xml.Element] =
    if page.doc.exists(_.publishesTei) || isCollector(page) then Seq.empty
    else sourceLink(page).toSeq

  /** Crumbs on the left. TEI, GitHub, and Cite on the right. */
  private def pathBar(crumbs: Seq[Xml.Node], links: Seq[Xml.Node]): Xml.Element =
    div(className := "store-path-bar", crumbs ++ links)

  /** TEI and GitHub, then Cite when this row carries it. The citation text is not shown. */
  private def documentLinks(page: MarkupPage, rendered: MarkupPage): Seq[Xml.Node] =
    val cite: Seq[Xml.Element] =
      if showsCitation(rendered) && (page.doc.exists(_.publishesTei) || isCollector(page))
      then Seq(copyButton(page))
      else Seq.empty
    val items: Seq[Xml.Element] = teiLink(page).toSeq ++ headerSourceLink(page).toSeq ++ cite
    if items.isEmpty then Seq.empty
    else Seq(p(className := "document-links", intersperse(items)))

  private def intersperse(links: Seq[Xml.Element]): Seq[Xml.Node] =
    links match
      case Seq() => Seq.empty
      case head +: tail =>
        Seq(head) ++ tail.flatMap(link => Seq(span(className := "bullet-divider", "·"): Xml.Node, link))

  /** Utilities row: a collector page, or a TEI document (including one that is not under a store). */
  private def headerSourceLink(page: MarkupPage): Option[Xml.Element] =
    if page.doc.exists(_.publishesTei) || isCollector(page) then sourceLink(page) else None

  private def teiLink(page: Page): Option[Xml.Element] =
    given Language.Spec = page.site.languageSpec
    Option.when(page.doc.exists(_.publishesTei))(
      a(
        href := page.publishedPath.withExtension(TeiDocumentPage.extension).toString,
        titleAttr := Messages.text("meta.publishedTei"),
        "TEI"
      )
    )

  private def sourceLink(page: Page): Option[Xml.Element] =
    page.sourcePath.map(_.toString).flatMap(page.site.git.blobUrl).map: url =>
      given Language.Spec = page.site.languageSpec
      val tip: String = Messages.text("meta.githubTip")
      a(
        className := "source-link",
        href := url,
        titleAttr := tip,
        aria("label") := tip,
        Icon.brand("github").html(ariaHidden = true)
      )

  /** Name page or ordinary note: after the GitHub link in `page-meta`, not in `document-links`. */
  private def metaCiteButton(page: MarkupPage, rendered: MarkupPage): Seq[Xml.Element] =
    if showsCitation(rendered) && !page.doc.exists(_.publishesTei) && !isCollector(page)
    then Seq(copyButton(page))
    else Seq.empty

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
    given Language.Spec = page.site.languageSpec
    val sentence: String = citationLine(page)
    val file: Option[String] = page.sourcePath.map(_.toString).flatMap(page.site.git.commitBlobUrl)
    if sentence.nonEmpty && file.nonEmpty then s"$sentence ${file.get}"
    else if sentence.nonEmpty then sentence
    else file.getOrElse("")

  /** Highwire and `z:` values printed by `Seo`. Title, URL, note author, and archive path match the clipboard. */
  private[publish] final case class CitationFields(
    title: Option[String],
    url: Option[String],
    language: Option[String],
    publisher: Option[String],
    authors: Seq[String],
    date: Option[String],
    itemType: String,
    archiveLocation: Option[String]
  )

  private[publish] def citationFields(page: MarkupPage): CitationFields =
    if page.store.exists(_.isCollection) then
      val address: String = collectionAddress(page)
      val visible: Option[String] = collectionVisibleTitle(page)
      CitationFields(
        title = visible.orElse(Option(address).filter(_.nonEmpty)),
        url = Option(Seo.canonical(page)).filter(_.nonEmpty),
        language = Option(page.lang).filter(_.nonEmpty),
        publisher = editionParty(page),
        authors = Nil,
        date = None,
        itemType = "document",
        archiveLocation = Option(address).filter(_.nonEmpty)
      )
    else
      val tei: Boolean = page.doc.exists(_.publishesTei)
      CitationFields(
        title = citationTitle(page),
        url = Option(Seo.canonical(page)).filter(_.nonEmpty),
        language = Option(page.lang).filter(_.nonEmpty),
        publisher = editionParty(page),
        authors = citationAuthors(page),
        date = citationDate(page),
        itemType = if tei then "document" else "webpage",
        archiveLocation = Option.when(tei)(addressLabel(page)).filter(_.nonEmpty)
      )

  /** TEI title is the archive path, or the page title when that path is empty.
    * A name page and a note use the page title. */
  private def citationTitle(page: Page): Option[String] =
    val chosen: String =
      if page.doc.exists(_.publishesTei) then
        val archive: String = addressLabel(page)
        if archive.nonEmpty then archive else page.title
      else page.title
    Option(chosen).filter(_.trim.nonEmpty)

  /** TEI `titleStmt/author`, one name per element, document order. `?` stays.
    * A note is the YAML author. A name page has none. */
  private def citationAuthors(page: Page): Seq[String] =
    if page.doc.exists(_.publishesTei) then
      page.doc.flatMap(_.documentHeader).toSeq.flatMap(_.authors).flatMap(nonEmptyText)
    else if page.doc.exists(_.asMarkup.isDefined) then
      page match
        case markup: MarkupPage => markup.author.map(_.trim).filter(_.nonEmpty).toSeq
        case _ => Seq.empty
    else Seq.empty

  /** TEI date is `creation/date/@when` only. A note uses a front-matter date. A name page has none. */
  private def citationDate(page: MarkupPage): Option[String] =
    if page.doc.exists(_.publishesTei) then
      page.doc.flatMap(_.documentHeader).flatMap(_.date).flatMap(_.get("when")).map(_.trim).filter(_.nonEmpty)
    else if page.doc.exists(_.entityKind.isDefined) then None
    else page.frontMatter.date.map(_.toString).filter(_.nonEmpty)

  /** Collection: address, visible title, credit, canonical URL.
    * TEI: archive path, credit, canonical URL, transcriber, translator.
    * A name page is the display name. A note is the title, then the YAML author last.
    * Neither copies an archive path.
    * Credit is the license name, then the edition title with the site URL, then the party as a host.
    * The page URL stays the address of the cited page. */
  private def citationLine(page: Page): String =
    given Language.Spec = page.site.languageSpec
    val parts: Seq[String] =
      if page.store.exists(_.isCollection) then
        Seq(
          Option(collectionAddress(page)).filter(_.nonEmpty),
          collectionVisibleTitle(page),
          creditClause(page),
          Some(Seo.canonical(page))
        ).flatten
      else if page.doc.exists(_.publishesTei) then
        val header: Option[DocumentHeader] = page.doc.flatMap(_.documentHeader)
        val transcriber: Option[String] = header
          .map(_.transcribers)
          .map(plainText)
          .filter(_.nonEmpty)
          .map(names => Messages.text("meta.transcriber", "names" -> names))
        val translator: Option[String] = header
          .map(_.translators)
          .map(plainText)
          .filter(_.nonEmpty)
          .map(names => Messages.text("meta.translator", "names" -> names))
        Seq(
          Option(addressLabel(page)).filter(_.nonEmpty),
          creditClause(page),
          Some(Seo.canonical(page)),
          transcriber,
          translator
        ).flatten
      else
        val author: Option[String] = citationAuthors(page).headOption
          .map(name => Messages.text("meta.author", "name" -> name))
        Seq(
          citationTitle(page),
          creditClause(page),
          Some(Seo.canonical(page)),
          author
        ).flatten
    if parts.isEmpty then "" else parts.mkString(". ") + "."

  /** Ancestors `addressLabel` would use, plus this collection. Not for documents. */
  private[page] def collectionAddress(page: Page): String =
    joinCrumbs(visibleAncestors(page) :+ page)

  private def collectionVisibleTitle(page: Page): Option[String] =
    page.store.flatMap(_.title).map(title =>
      PlainText.visible(title, skipNotes = true, skipTips = true).trim
    ).filter(_.nonEmpty)

  /** Store crumbs, with the single root store omitted, then this document. */
  private[page] def addressLabel(page: Page): String =
    val self: Seq[Page] = if page.store.isEmpty then Seq(page) else Seq.empty
    joinCrumbs(visibleAncestors(page) ++ self)

  private def attributionName(page: Page): Option[String] =
    page.site.config.attribution.map(_.name.trim).filter(_.nonEmpty)

  /** Edition title, then the attribution party. License is not included. */
  private def editionParty(page: Page): Option[String] =
    val title: Option[String] = Option(page.site.config.title).map(_.trim).filter(_.nonEmpty)
    val parts: Seq[String] = title.toSeq ++ attributionName(page).toSeq
    Option.when(parts.nonEmpty)(parts.mkString(", "))

  /** License name, then the edition with the site URL as configured, then the party as a host.
    * Any may be absent. */
  private def creditClause(page: Page): Option[String] =
    val licenseName: Option[String] = page.site.config.license.map(_.name.trim).filter(_.nonEmpty)
    val title: Option[String] =
      Option(page.site.config.title).map(_.trim).filter(_.nonEmpty)
        .map(name => withUrl(name, Some(page.site.uri.toString)))
    val party: Option[String] =
      attributionName(page).map(name =>
        withUrl(name, page.site.config.attribution.flatMap(_.link).map(citationAddress))
      )
    val parts: Seq[String] = licenseName.toSeq ++ title.toSeq ++ party.toSeq
    Option.when(parts.nonEmpty)(parts.mkString(", "))

  /** The page URL is a separate clause. This is the address of the named thing. */
  private def withUrl(name: String, url: Option[String]): String =
    url.map(_.trim).filter(_.nonEmpty).fold(name)(link => s"$name ($link)")

  /** Host named in the copied citation. The stored link stays a URL for the TEI pointer. */
  private def citationAddress(url: String): String =
    val bare: String = url.trim.stripPrefix("https://").stripPrefix("http://")
    if bare.endsWith("/") then bare.dropRight(1) else bare

  private def nonEmptyText(element: Xml.Element): Option[String] =
    Option(element.getText).map(_.trim).filter(_.nonEmpty)

  private def plainText(elements: Seq[Xml.Element]): String =
    elements.flatMap(nonEmptyText).mkString(", ")

  private def documentHeaderTable(page: MarkupPage): Option[Xml.Element] =
    given Language.Spec = page.site.languageSpec
    page.doc.flatMap(_.documentHeader).filter(meta => !meta.isEmpty && isCollectionDocument(page)).flatMap: meta =>
      val description: Xml.Element =
        val cell: Xml.Element = valueTd(convertedNodes(page, meta.description.fold(Seq.empty[Xml.Node])(_.getChildren)))
        meta.description.flatMap(xmlLang).fold(cell)(cell.set(XmlAttribute.Lang, _))
      val rows: Seq[Xml.Element] = Seq(
        headerRow(Messages.text("doc.description"), description),
        headerRow(Messages.text("doc.date"), keptCell(page, dateCell(meta.date))),
        headerRow(Messages.text("doc.who"), whoCell(page, meta.authors)),
        headerRow(Messages.text("doc.to"), addresseeCell(page, meta.addressee)),
        headerRow(Messages.text("doc.transcriber"), keptCell(page, joinedInner(meta.transcribers))),
        headerRow(Messages.text("doc.translation"), keptCell(page, joinedInner(meta.translators)))
      ).flatten
      Option.when(rows.nonEmpty)(
        Xml.element(XmlElement.Table).addClass("document-header").setChildren(rows)
      )

  private[page] def isCollectionDocument(page: Page): Boolean =
    page.store.isEmpty &&
      collectorAncestors(page).exists(_.store.exists(_.isCollection))

  /** A line whose converted value has no text is omitted. `?` and other authored text stay. */
  private def headerRow(heading: String, cell: Xml.Element): Option[Xml.Element] =
    Option.when(hasVisibleContent(cell.getChildren))(
      Xml.element(XmlElement.Tr).setChildren(Seq(
        Xml.element(XmlElement.Td).addClass("heading").setText(heading),
        cell
      ))
    )

  private def valueTd(nodes: Xml.Nodes): Xml.Element =
    Xml.element(XmlElement.Td).addClass("value").setChildren(nodes)

  /** Editorial cell. A kept `date`, or a span that replaced a discarded wrapper, is inline, so it needs `dir`. */
  private def keptCell(page: Page, nodes: Xml.Nodes): Xml.Element =
    valueTd(dirWhereKept(convertedNodes(page, nodes)))

  private def whoCell(page: MarkupPage, authors: Seq[Xml.Element]): Xml.Element =
    val value: Xml.Nodes = dirWhereKept(convertedNodes(page, joinedInner(authors)))
    val cell: Xml.Element = valueTd(value)
    // A text-only author is not an element. Groups are the `", "` joins, not the element list.
    def groups(nodes: Xml.Nodes): Seq[Xml.Nodes] =
      if nodes.isEmpty then Seq.empty
      else
        val (group, rest) = nodes.span(node => !node.asText.contains(nameJoin))
        group +: (if rest.isEmpty then Seq.empty else groups(rest.drop(1)))
    val langs: Seq[Option[String]] = groups(value).map: group =>
      val found: Seq[Option[String]] = group.flatMap(_.asElement).map(htmlLang)
      found.flatten.distinct match
        case Seq(code) if found.forall(_.isDefined) => Some(code)
        case _ => None
    if !containsLang(value) then withUnmarkedDocumentLang(page, cell, value)
    else langs.flatten.distinct match
      case Seq(code) if langs.forall(_.isDefined) => cell.set(XmlAttribute.Lang, code)
      case _ => cell.setChildren(value.map: node =>
        node.asElement match
          case Some(el) if !el.isNamed("span") => withContentDir(el)
          case _ => node
      )

  private def addresseeCell(page: MarkupPage, addressee: Option[Xml.Element]): Xml.Element =
    val value: Xml.Nodes = convertedNodes(page, addressee.toSeq.map(el => el: Xml.Node))
    val cell: Xml.Element = valueTd(value)
    value.flatMap(_.asElement) match
      case Seq(el) =>
        htmlLang(el).fold(withUnmarkedDocumentLang(page, cell, value)): _ =>
          val directed: Xml.Node = withContentDir(el)
          cell.setChildren(value.map(node => if node.asElement.exists(_ eq el) then directed else node))
      case _ =>
        if containsLang(value) then cell else withUnmarkedDocumentLang(page, cell, value)

  /** An unmarked name in another script inherits the store header. Hebrew letters still take the document language. */
  private def withUnmarkedDocumentLang(page: MarkupPage, cell: Xml.Element, nodes: Xml.Nodes): Xml.Element =
    if Footnote.contentDir(page.lang) == "ltr" || hasDocumentScript(page.lang, visibleText(nodes)) then
      page.withDocumentLang(cell)
    else cell

  private def visibleText(nodes: Xml.Nodes): String =
    nodes.map(visibleTextNode).mkString

  private def visibleTextNode(node: Xml.Node): String =
    node.asText.orElse(node.asElement.map(el => visibleText(el.getChildren))).getOrElse("")

  private def hasDocumentScript(code: String, text: String): Boolean =
    val hit: Character.UnicodeBlock => Boolean = scriptOf(code)
    def rest(text: String): Boolean =
      if text.isEmpty then false
      else
        val cp: Int = text.codePointAt(0)
        val block: Character.UnicodeBlock = Character.UnicodeBlock.of(cp)
        (block != null && hit(block)) || rest(text.substring(Character.charCount(cp)))
    rest(text)

  private def scriptOf(code: String): Character.UnicodeBlock => Boolean =
    val primary: String = code.takeWhile(_ != '-').toLowerCase
    if primary == "he" || primary == "yi" then _.eq(Character.UnicodeBlock.HEBREW)
    else if Set("ar", "ota", "fa").contains(primary) || code.contains("-Arab-AR") then arabicBlock
    else _ => true

  private def arabicBlock(block: Character.UnicodeBlock): Boolean =
    block.eq(Character.UnicodeBlock.ARABIC) ||
      block.eq(Character.UnicodeBlock.ARABIC_SUPPLEMENT) ||
      block.eq(Character.UnicodeBlock.ARABIC_EXTENDED_A) ||
      block.eq(Character.UnicodeBlock.ARABIC_PRESENTATION_FORMS_A) ||
      block.eq(Character.UnicodeBlock.ARABIC_PRESENTATION_FORMS_B)

  /** Same string `copyContentLang` copies. Not `MarkupPage.languageCode`. */
  private def xmlLang(element: Xml.Element): Option[String] =
    element.get(XmlAttribute.XmlLang).map(_.trim).filter(_.nonEmpty)

  private def htmlLang(element: Xml.Element): Option[String] =
    element.get(XmlAttribute.Lang).map(_.trim).filter(_.nonEmpty)

  private def containsLang(nodes: Xml.Nodes): Boolean =
    nodes.exists(node => node.asElement.exists(el => htmlLang(el).isDefined || containsLang(el.getChildren)))

  /** Inline `lang` does not isolate. Direction is `Footnote.contentDir`. */
  private def withContentDir(element: Xml.Element): Xml.Element =
    htmlLang(element).fold(element)(code => element.set("dir", Footnote.contentDir(code)))

  /** A discarded `author`, `editor`, or dateless `date` keeps its `xml:lang` on a span. */
  private def discardedChildren(element: Xml.Element): Xml.Nodes =
    xmlLang(element).fold(element.getChildren): code =>
      Seq(Xml.element(XmlElement.Span).set(XmlAttribute.XmlLang, code).setChildren(element.getChildren))

  private def dirWhereKept(nodes: Xml.Nodes): Xml.Nodes =
    def walk(nodes: Xml.Nodes): Xml.Nodes =
      nodes.map(node => node.asElement.fold(node) { el =>
        val walked: Xml.Element = el.setChildren(walk(el.getChildren))
        xmlLang(walked) match
          case Some(code) if walked.isNamed("span") =>
            walked.set(XmlAttribute.Lang, code).set("dir", Footnote.contentDir(code))
          case _ if walked.isNamed("date") => withContentDir(walked)
          case _ => walked
      })
    walk(nodes)

  private def hasVisibleContent(nodes: Xml.Nodes): Boolean =
    nodes.exists(hasVisibleNode)

  private def hasVisibleNode(node: Xml.Node): Boolean =
    node.asText.exists(_.trim.nonEmpty) ||
      node.asElement.exists(_.getChildren.exists(hasVisibleNode))

  private[page] def dateCell(date: Option[Xml.Element]): Xml.Nodes =
    date.fold(Seq.empty[Xml.Node]): el =>
      def present(name: String): Option[String] =
        el.get(name).map(_.trim).filter(_.nonEmpty)
      val notes: Xml.Nodes = el.childElements.filter(_.isNamed("note")).toSeq
      present("when") match
        case Some(when) => Seq(el.setChildren(Seq(Xml.text(when)) ++ notes))
        case None if Seq("from", "to", "notBefore", "notAfter").exists(name => present(name).isDefined) =>
          Seq(el)
        case None => discardedChildren(el)

  private val nameJoin: String = ", "

  private[page] def joinedInner(elements: Seq[Xml.Element]): Xml.Nodes =
    val inners: Seq[Xml.Nodes] = elements.map(discardedChildren)
    inners match
      case Seq() => Seq.empty
      case Seq(one) => one
      case many => many.reduce((left, right) => left ++ Seq(Xml.text(nameJoin)) ++ right)

  private def convertedNodes(page: Page, nodes: Xml.Nodes): Xml.Nodes =
    if nodes.isEmpty then Seq.empty
    else resolvedFragment(page, Xml.element(XmlElement.Span).setChildren(nodes)).getChildren
