package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.js
import org.podval.tools.publish.markup.{Apparatus, CategoryTarget, LanguageClass, LanguageCode, Messages,
  TeiHtmlXmlWriterConfig}
import org.podval.tools.publish.path.{Path, UrlPath}
import org.podval.tools.publish.site.{Seo, Site}
import org.podval.tools.publish.util.Icon
import org.podval.xml.{Xml, XmlAttribute, XmlElement}
import org.podval.xml.dsl.{*, given}

abstract class MarkupPage(site: Site, path: Path) extends Page(site, path) with PageWithContent:
  override def titleDefault: String = path.fileName

  /** Stored document code. Loading content is the side effect that fills it.
    * Bibliography calls this during conversion; a second load would recurse. */
  final def languageCode: LanguageCode =
    val siteCode: LanguageCode =
      site.language.code.getOrElse(LanguageCode.catalog(Language.English))
    source.fold(siteCode) { pageSource =>
      pageSource.documentLanguage.getOrElse {
        val _ = pageSource.content
        pageSource.documentLanguage.getOrElse(siteCode)
      }
    }

  final def lang: String = languageCode.code

  final def interfaceCode: String = site.language.interface.name

  final def interfaceDir: String = site.language.direction

  final def languagesDiffer: Boolean = lang != interfaceCode

  /** Interface `lang` and `dir` when the document is a different language. */
  final def withInterfaceLang(element: Xml.Element): Xml.Element =
    if !languagesDiffer then element
    else element.set(XmlAttribute.Lang, interfaceCode).set("dir", interfaceDir)

  /** Document `lang` when it differs from the interface. */
  final def withDocumentLang(element: Xml.Element): Xml.Element =
    if !languagesDiffer then element
    else element.set(XmlAttribute.Lang, lang)

  /** Owning full page for a chunk. Every other page, including the facsimile viewer, is `this`. */
  protected def proseOwner: MarkupPage = this

  private def stampProse(root: Xml.Element): Xml.Element =
    val owner: MarkupPage = proseOwner
    if !owner.languagesDiffer then root
    else if root.isNamed("TEI") then stampBareText(root, owner)
    else if root.getNonEmpty(XmlAttribute.Lang).isEmpty then owner.withDocumentLang(root)
    else root

  /** `lang` on `text` only. Footnote lists are siblings of `text` and must not inherit it. */
  private def stampBareText(tei: Xml.Element, owner: MarkupPage): Xml.Element =
    tei.setChildren(tei.getChildren.map: node =>
      node.asElement match
        case Some(text) if text.isNamed("text") && text.getNonEmpty(XmlAttribute.Lang).isEmpty =>
          owner.withDocumentLang(text)
        case _ => node
    )

  private var sourceVar: Option[PageSource] = None
  final def setSource(source: PageSource): Unit = this.sourceVar = Some(source)
  final override def source: Option[PageSource] = sourceVar

  // One-list prose. A soft miss during load replaces `EntityListsContent`, so the file cannot live there.
  private var inlineListProseVar: Option[PageSource] = None
  final def inlineListProse: Option[PageSource] = inlineListProseVar
  final def setInlineListProse(source: PageSource): Unit = inlineListProseVar = Some(source)

  // Same-stem Markdown or AsciiDoc on a store or collection. Not the page source.
  private var storeProseVar: Option[PageSource] = None
  final def storeProse: Option[PageSource] = storeProseVar
  final def setStoreProse(source: PageSource): Unit = storeProseVar = Some(source)

  /** Sidecar `h1`, else its front-matter title. Empty strings are skipped. */
  private[publish] def storeProseTitle: Option[String] =
    storeProse.flatMap(_.content.authoredTitle)

  /** Sidecar title when it has one. Otherwise the catalog `title`. */
  final def displayTitle: String = storeProseTitle.getOrElse(title)

  final def tags: List[String] =
    AuthoredHarvest.ownFrontMatter(this).toList.flatMap(_.tags)

  final def categories: List[CategoryTarget] =
    AuthoredHarvest.ownFrontMatter(this).toList.flatMap(_.categories)

  final def author: Option[String] =
    AuthoredHarvest.ownFrontMatter(this).flatMap(_.author)

  def prev: Option[Page]
  def next: Option[Page]

  def pagerPrev: Option[Page] = None
  def pagerNext: Option[Page] = None

  def hasSyntheticContent: Boolean = false

  protected def extraLibraries: List[js.JSLibrary] = Nil

  protected def syntheticContentOpt: Option[Xml.Element] = None

  final override def textContent: String = htmlString(markupContent, syntheticContentOpt)

  protected def htmlString(
    markup: Option[Xml.Element],
    synthetic: Option[Xml.Element]
  ): String =
    TeiHtmlXmlWriterConfig.render(pageRoot(
      pageHeader = pageHeader,
      markupContent = markup,
      syntheticContent = synthetic
    ))

  def markupContent: Option[Xml.Element]

  final def markupContent(
    sectionId: Option[String],
    isTerminal: Boolean
  ): Option[Xml.Element] = content.flatMap(_.markupContent(sectionId, isTerminal))

  def pageHeader: Option[Xml.Element]

  // Other HTML/PDF views of the same document (site-header icons). Empty unless this
  // is a FullMarkupPage or one of its chunks.
  protected def formatSourcePage: Option[FullMarkupPage] = None
  protected def formatIsChunked: Boolean = false
  protected def formatIsFacsimile: Boolean = false
  protected def isFacsimileViewer: Boolean = false

  /** Owning full transcription only. Chunks and the viewer stay without a pane. */
  protected def facsimileAside: Option[Xml.Element] = None

  final def formatLinks: Seq[Xml.Element] = formatSourcePage.toSeq.flatMap: page =>
    given Language.Spec = site.languageSpec
    val onePage: Option[Xml.Element] =
      if formatIsFacsimile then
        Some(formatLink(
          UrlPath.encodePath(page.publishedPath.toString),
          Icon.fileLines,
          Messages.text("format.transcription"),
          NamedWindows.targetAttr(page).orElse(Some(FacsimilePages.textTarget))
        ))
      else Option.when(formatIsChunked)(
        formatLink(UrlPath.encodePath(page.publishedPath.toString), Icon.fileLines, Messages.text("format.onePage"))
      )
    val chunked: Option[Xml.Element] =
      Option.when(!formatIsChunked && !formatIsFacsimile && page.chunk)(
        formatLink(
          UrlPath.encodePath(page.publishedPath.add(DirectoryPage.fileName).html.toString),
          Icon.tableList,
          Messages.text("format.chunked")
        )
      )
    val pdf: Option[Xml.Element] = Option.when(page.pdf)(
      formatLink(UrlPath.encodePath(page.path.withExtension(PdfPage.extension).toString), Icon.pdf, "PDF")
    )
    val facsimile: Option[Xml.Element] = Option.when(!formatIsFacsimile)(
      site.pages.facsimilePage(page).map: viewer =>
        formatLink(
          UrlPath.encodePath(viewer.publishedPath.toString),
          Icon.images,
          site.terms.heading("facsimile"),
          NamedWindows.targetAttr(viewer).orElse(Some(FacsimilePages.facsimileTarget))
        )
    ).flatten
    // Chunks and the viewer use the full document's .xml, not their own path. No target: this is not the facsimile pair.
    val teiUrl: String =
      UrlPath.encodePath(page.publishedPath.withExtension(TeiDocumentPage.extension).toString)
    val teiLabel: String = Messages.text("meta.publishedTei")
    val tei: Option[Xml.Element] =
      Option.when(page.doc.exists(_.publishesTei))(
        a(
          className := "nav-item page-format page-format-tei",
          href := teiUrl,
          titleAttr := teiLabel,
          aria("label") := teiLabel,
          "TEI"
        )
      )
    if formatIsFacsimile then Seq(onePage, tei, chunked, pdf, facsimile).flatten
    else Seq(onePage, chunked, pdf, facsimile, tei).flatten

  final def translationLinks: Seq[Xml.Element] =
    val page: MarkupPage = formatSourcePage.getOrElse(this)
    if page.isReading then Seq.empty
    else site.pages.alternates.others(page).map: member =>
      a(
        className := "nav-item translation",
        href := UrlPath.encodePath(member.page.publishedPath.toString),
        langAttr := member.code,
        attr("hreflang") := member.code,
        NamedWindows.targetAttr(member.page).map(name => target := name),
        Alternates.autonym(member)
      )

  /** On the original only, after the language links. Not an autonym and not `hreflang`. */
  final def readingLinks: Seq[Xml.Element] =
    val page: MarkupPage = formatSourcePage.getOrElse(this)
    page.readingOf.toSeq.map: reading =>
      a(
        className := "nav-item reading",
        href := UrlPath.encodePath(reading.publishedPath.toString),
        NamedWindows.targetAttr(reading).map(name => target := name),
        "[reg]"
      )

  private def formatLink(
    url: String,
    icon: Icon,
    label: String,
    target: Option[String] = None
  ): Xml.Element =
    a(
      className := "nav-item page-format",
      href := url,
      titleAttr := label,
      aria("label") := label,
      target.map(name => attr("target") := name),
      icon.html
    )

  // Based on https://github.com/jekyll/minima
  private def pageRoot(
    pageHeader: Option[Xml.Element],
    markupContent: Option[Xml.Element],
    syntheticContent: Option[Xml.Element]
  ): Xml.Element =
    def getLanguages(element: Xml.Element): Seq[String] =
      if element.isElement(XmlElement.Code)
      then element.getPrefixedClasses(LanguageClass.prefix)
      else element.flatMapElements(getLanguages)

    given Language.Spec = site.languageSpec
    val languages: Set[String] = markupContent.fold(Set.empty)(getLanguages(_).toSet)
    val languagesToHighlight: Set[String] =
      languages -- Set(LanguageClass.mermaid, LanguageClass.query, LanguageClass.tasks)

    val articleBody: Seq[Xml.Element] = Seq(markupContent, syntheticContent).flatten.map(stampProse)
    val companion: Option[Xml.Element] = facsimileAside
    // `className :=` replaces, so wide and facsimile share one string with the aside.
    val htmlClass: String = Seq(
      Option.when(isCollectionIndex)("wide"),
      Option.when(isFacsimileViewer)("facsimile"),
      Option.when(companion.isDefined)("facsimile-aside")
    ).flatten.mkString(" ")

    val libraries: List[js.JSLibrary] =
      List(
        Option.when(languagesToHighlight.nonEmpty)(js.Highlights(languagesToHighlight)),
        Some(js.MathJax),
        Some(js.FontAwesome),
        Option.when(languages.contains(LanguageClass.mermaid))(js.Pele),
        site.googleAnalytics.map(id => js.GoogleAnalytics(id.written))
      ).flatten ++ extraLibraries

    val headContributions: List[js.HeadContribution] = libraries :+ site

    val apparatusKinds: List[Apparatus] = site.readerFeatures.apparatus
    html(
      langAttr := site.language.htmlToken,
      attr("dir") := interfaceDir,
      attr("data-interface-lang") := interfaceCode,
      attr("data-settings-default-on") := SiteChrome.settingsDefaultOn.mkString(" "),
      attr("data-settings-default-off") := SiteChrome.settingsDefaultOff.mkString(" "),
      attr("data-apparatus-modes") := SiteChrome.apparatusModes.map(_.token).mkString(" "),
      attr("data-color-schemes") := SiteChrome.colorSchemes.map(_.token).mkString(" "),
      attr("data-hljs-dark") := js.Highlights.dark,
      attr("data-hljs-media-off") := js.Highlights.mediaNotAll,
      head(
        meta(charset := "utf-8"),
        meta(name := "viewport", contentAttr := "width=device-width, initial-scale=1"),
        Seo.head(this),
        site.favicon,
        site.license,
        Sitemap.sitemapLink,
        Feed.feedMeta(site),
        mentionsHeadLinks,
        pagerPrev.map(p => link(rel := "prev", href := UrlPath.encodePath(p.path.toString))),
        pagerNext.map(p => link(rel := "next", href := UrlPath.encodePath(p.path.toString))),
        headContributions.flatMap(_.styleLinks),
        headContributions.flatMap(_.headScripts)
      ),
      body(
        site.siteHeader(this),
        main(className := "page-content", aria("label") := Messages.text("nav.content"),
          div(className := "wrapper",
            article(className := "page",
              pageHeader,
              div(className := "page-body",
                articleBody ++ site.categories.html(this).toSeq
              )
            ),
            site.backLinks.html(this),
            site.transclusions.html(this)
          ),
          companion
        ),
        libraries.flatMap(_.scripts)
      )
    ).when(htmlClass.nonEmpty)(className := htmlClass)
     .when(site.config.namedWindows)(attr("data-window-name") := NamedWindows.of(this))
     .when(apparatusKinds.nonEmpty)(attr("data-apparatus-names") := apparatusKinds.map(_.settingName).mkString(" "))
     .when(apparatusKinds.nonEmpty)(attr("data-apparatus-kinds") := apparatusKinds.map(_.token).mkString(" "))

  /** Not site-wide. `Feed.feedMeta` stays on every page; these are the catalog and the person-list page. */
  protected def mentionsHeadLinks: Seq[Xml.Element] =
    MentionsJson.headLinks(this)

  private def isCollectionIndex: Boolean =
    doc.exists(_.wide)
