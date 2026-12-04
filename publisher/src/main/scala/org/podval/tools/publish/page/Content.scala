package org.podval.tools.publish.page

import org.podval.metadata.{Language, Name, Term}
import org.podval.tools.publish.markup.{CollectionPart, DocumentHeader, EntityKind, EntityListSpec, Footnote, Geo, Ids,
  IndexLabel, Link, Markup, PageErrorKind, PageType, Pb, StoreIndex, StoreListing, TeiMarkup, Toc, WikiBlocks, WikiLink}
import org.podval.tools.publish.site.Path
import org.podval.xml.{Xml, XmlAttribute, XmlElement}

private[publish] enum Apparatus derives CanEqual:
  case Add, Del, See
  def token: String = this match
    case Add => "add"
    case Del => "del"
    case See => "see"

private[publish] object Apparatus:
  def fromToken(token: String): Option[Apparatus] =
    values.find(_.token == token)

/** Choice, apparatus, and unresolved citation hrefs on one tree. Not glossary. */
private[publish] final class NodeFeatures(
  val choice: Boolean,
  val apparatus: Set[Apparatus],
  val citations: Seq[NodeFeatures.Citation]
):
  def union(other: NodeFeatures): NodeFeatures = NodeFeatures(
    choice || other.choice,
    apparatus.union(other.apparatus),
    citations ++ other.citations
  )

private[publish] object NodeFeatures:
  final class Citation(val href: String, val kind: Option[EntityKind])

  val empty: NodeFeatures = NodeFeatures(false, Set.empty, Nil)

  /** Same node tests as the old site walk. Stop at `code` and do not enter it.
    * A direct `teiHeader` is skipped only when `skipDirectHeader` and the root is `TEI`.
    */
  def scan(root: Xml.Element, skipDirectHeader: Boolean, recordCitations: Boolean): NodeFeatures =
    var choice: Boolean = false
    var apparatus: Set[Apparatus] = Set.empty
    var citations: List[Citation] = Nil
    def visit(element: Xml.Element, dropChildHeader: Boolean): Unit =
      if !element.isNamed(XmlElement.Code.localName) then
        if element.isNamed("choice") then choice = true
        if element.isElement(XmlElement.Span) then
          element.get("data-apparatus").flatMap(Apparatus.fromToken) match
            case Some(kind) => apparatus = apparatus + kind
            case None => ()
        if recordCitations && Link.isInternal(element) && !WikiLink.isTranscluded(element) then
          element.getHref.foreach: href =>
            citations = Citation(
              href,
              EntityKind.values.find(entityKind => element.hasClass(entityKind.nameElement))
            ) :: citations
        element.childElements.foreach: child =>
          if !(dropChildHeader && child.isNamed("teiHeader")) then visit(child, dropChildHeader = false)
    val dropDirectHeader: Boolean = skipDirectHeader && root.isNamed("TEI")
    visit(root, dropDirectHeader)
    NodeFeatures(choice, apparatus, citations.reverse)

  def fromElements(elements: Seq[Xml.Element], recordCitations: Boolean): NodeFeatures =
    elements.foldLeft(empty)((acc, element) =>
      acc.union(scan(element, skipDirectHeader = false, recordCitations))
    )

/** Prepared-tree features. `teiHeaderOnly` is used only when the document still publishes that header. */
private[publish] final class LocalFeatures(
  val glossary: Boolean,
  val published: NodeFeatures,
  val teiHeaderOnly: NodeFeatures
)

private[publish] object LocalFeatures:
  val empty: LocalFeatures = LocalFeatures(false, NodeFeatures.empty, NodeFeatures.empty)

/** Kind of a source page. At most one of store / entity-lists / TEI document / entity / markup. */
sealed abstract class Content:
  def xml: Xml.Element
  def toc: Toc = Toc.empty
  def ids: Ids = Ids.empty
  def blocks: WikiBlocks = WikiBlocks.empty
  def footnotes: Map[String, Footnote] = Map.empty
  def glossaryDefinitions: Map[String, Xml.Nodes] = Map.empty
  def bibliographyDefinitions: Map[String, Xml.Nodes] = Map.empty
  def localFeatures: LocalFeatures = LocalFeatures.empty

  /** Collection index layout (`html.wide`). True only for `StoreContent.isCollection`. */
  final def wide: Boolean = this match
    case store: StoreContent => store.isCollection
    case _ => false

  def listTitle: Option[String] = None

  /** No `ul.page-list`. Collection or entity-lists. */
  final def suppressDirectoryListing: Boolean = this match
    case store: StoreContent => store.isCollection
    case _: EntityListsContent => true
    case _ => false

  /** This is a TEI document (`DocumentContent`). */
  final def publishesTei: Boolean = this match
    case _: DocumentContent => true
    case _ => false

  /** See `publishesTei`. */
  final def documentHeader: Option[DocumentHeader] = this match
    case document: DocumentContent => Some(document.header)
    case _ => None

  def entityKind: Option[EntityKind] = None
  def entityRole: Option[String] = None
  def entityDisplayName: Option[String] = None
  def mentions: Seq[NameMention] = Seq.empty
  def geo: Option[Geo] = None

  final def asStore: Option[StoreContent] = this match
    case store: StoreContent => Some(store)
    case _ => None

  final def asEntityLists: Option[EntityListsContent] = this match
    case lists: EntityListsContent => Some(lists)
    case _ => None

  final def asMarkup: Option[MarkupContent] = this match
    case markup: MarkupContent => Some(markup)
    case _ => None

  /** Map and list absorption, and the note header. A failed read stays out of `asMarkup`. */
  final def isMarkupProse: Boolean = this match
    case _: MarkupContent | _: MalformedContent => true
    case _ => false

  /** The only per-kind render.
    * A non-collection store is sidecar prose, or `None` (the directory list is synthetic).
    * A collection is that prose, then `CollectionIndex.generate`.
    * Entity-lists is `EntityLists.generate` plus optional `inlineListProse`.
    */
  def markupBody(
    pageContent: PageContent,
    sectionId: Option[String],
    isTerminal: Boolean
  ): Option[Xml.Element] = None

object Content:
  final class Prepared(
    val xml: Xml.Element,
    val toc: Toc,
    val ids: Ids,
    val blocks: WikiBlocks,
    val footnotes: Map[String, Footnote],
    val glossaryDefinitions: Map[String, Xml.Nodes],
    val bibliographyDefinitions: Map[String, Xml.Nodes],
    val localFeatures: LocalFeatures
  )

  def parse(
    source: PageSource,
    xml: Xml.Element,
    firstReading: Boolean
  ): (Option[Xml.Element], Content) =
    if TeiMarkup.isStoreRoot(xml) then
      val merged: StoreIndex = StoreIndex.fromRoot(xml)
      val label: IndexLabel =
        resolveLabel(source, merged.ref, merged.plural, authored = merged.names.nonEmpty)
      val store: StoreContent = new StoreContent(StoreIndex.decoded(merged, label))
      if firstReading then
        (store.title.toSeq ++ store.description.toSeq ++ store.body.toSeq).foreach: fragment =>
          TeiMarkup.reportSourceErrors(fragment, source, namesWithoutRef = true)
        // A re-home parses again with `firstReading` true. Keep the detail the scan stored.
        StoreListing.rejected(store.listings).foreach: text =>
          val detail: String = s"store file '$text' is not a file name"
          if !source.page.site.errors.recorded(source.sourcePath, PageErrorKind.FileName, detail) then
            source.error(PageErrorKind.FileName, detail)
      (store.title, store)
    else xml.getName.localName match
      case "entityLists" =>
        val harvested: EntityListSpec.Index = EntityListSpec.fromRoot(xml)
        val label: IndexLabel =
          resolveLabel(source, harvested.ref, harvested.plural, authored = harvested.title.exists(_.trim.nonEmpty))
        val index: EntityListSpec.Decoded = EntityListSpec.decoded(harvested, label)
        val text: Option[String] = label match
          case IndexLabel.PluralTerm(term) =>
            given Language.Spec = source.languageSpec
            val heading: String = source.page.site.terms.pluralHeading(term.id)
            Option(heading).filter(_.nonEmpty).orElse(index.title.filter(_.nonEmpty))
          case IndexLabel.NoLabel =>
            index.title.filter(_.nonEmpty)
        val lists: EntityListsContent = new EntityListsContent(
          title = text.map(value => Xml.element(XmlElement.Title).setText(value)),
          index = index
        )
        (lists.title, lists)
      case "TEI" =>
        val header: DocumentHeader = DocumentHeader.fromRoot(xml)
        if firstReading then
          TeiMarkup.reportSourceErrors(xml, source, namesWithoutRef = true)
        val mentions: Seq[NameMention] = NameMentions.harvest(xml)
        val processed: Markup.Processed = source.markup.process(xml, source)
        (processed.title, DocumentContent(header, mentions, PageContent.prepareAuthored(source, processed.body)))
      case name =>
        EntityKind.forElement(name) match
          case Some(kind) =>
            val role: Option[String] = xml.get(XmlAttribute.Role).map(_.trim).filter(_.nonEmpty)
            val displayName: Option[String] = entityName(xml, kind)
            val geo: Option[Geo] =
              if kind != EntityKind.Place then None
              else
                val texts: Seq[String] =
                  xml.gather(el => Option.when(el.isNamed("geo"))(el.getText.trim)).filter(_.nonEmpty).toSeq
                val parsed: Seq[(String, Option[Geo])] = texts.map(text => text -> Geo.parse(text))
                val parsedGeo: Option[Geo] = parsed.collectFirst { case (_, Some(point)) => point }
                if firstReading && !source.page.site.errors.recorded(source.sourcePath, PageErrorKind.BadGeo) then
                  parsed.collectFirst { case (text, None) => text }.foreach: text =>
                    source.error(PageErrorKind.BadGeo, s"bad geo: $text")
                parsedGeo
            if firstReading then
              TeiMarkup.reportSourceErrors(xml, source, namesWithoutRef = false)
              displayName.foreach: display =>
                val expected: String = TeiMarkup.expectedEntityFileName(display)
                val id: String = source.sourcePath.fileName
                // `@stable` keeps a published id when the heading differs. `1` matches `@missing`.
                if expected != id && !Pb.truth(xml.get("stable")) then
                  source.error(PageErrorKind.MisnamedEntity, s"should be named '$expected'")
            val processed: Markup.Processed = source.markup.process(xml, source)
            (processed.title, EntityContent(kind, role, displayName, geo, PageContent.prepareAuthored(source, processed.body)))
          case None =>
            val processed: Markup.Processed = source.markup.process(xml, source)
            (processed.title, MarkupContent(PageContent.prepareAuthored(source, processed.body)))

  /** `ref` and `plural` are a pair. Decode has no source path, so the page error carries it. */
  private def resolveLabel(
    source: PageSource,
    ref: Option[String],
    plural: Boolean,
    authored: Boolean
  ): IndexLabel =
    def reject(text: String): IndexLabel =
      // A year/tree/flat re-home parses this file again. Keep the scan's row.
      if !source.page.site.errors.recorded(source.sourcePath, PageErrorKind.BadLabel) then
        source.error(PageErrorKind.BadLabel, text)
      IndexLabel.NoLabel
    if plural && ref.isEmpty then reject("plural without ref")
    else ref match
      case None => IndexLabel.NoLabel
      case Some(_) if !plural => reject("ref without plural")
      case Some(_) if authored => reject("ref with names")
      case Some(id) =>
        source.page.site.terms.terms.find(_.id == id) match
          case Some(term) => IndexLabel.PluralTerm(term)
          case None => reject(s"Unknown term: $id")

  private def entityName(xml: Xml.Element, kind: EntityKind): Option[String] =
    xml.childElements
      .find(_.isNamed(kind.nameElement))
      .map(_.getText.trim)
      .filter(_.nonEmpty)

sealed abstract class AuthoredContent(
  prepared: Content.Prepared
) extends Content:
  final override def xml: Xml.Element = prepared.xml
  final override def toc: Toc = prepared.toc
  final override def ids: Ids = prepared.ids
  final override def blocks: WikiBlocks = prepared.blocks
  final override def footnotes: Map[String, Footnote] = prepared.footnotes
  final override def glossaryDefinitions: Map[String, Xml.Nodes] = prepared.glossaryDefinitions
  final override def bibliographyDefinitions: Map[String, Xml.Nodes] = prepared.bibliographyDefinitions
  final override def localFeatures: LocalFeatures = prepared.localFeatures

  def selectedXml(selected: Xml.Element, page: Page): Xml.Element = selected

  final override def markupBody(
    pageContent: PageContent,
    sectionId: Option[String],
    isTerminal: Boolean
  ): Option[Xml.Element] =
    Some(pageContent.renderAuthored(this, sectionId, isTerminal))

final class DocumentContent(
  val header: DocumentHeader,
  override val mentions: Seq[NameMention],
  prepared: Content.Prepared
) extends AuthoredContent(prepared):
  /** Raw cells the collector table publishes when this document sits in a collection. No citation hrefs. */
  private[publish] val headerFeatures: NodeFeatures = NodeFeatures.fromElements(
    header.description.toSeq ++ header.authors ++ header.addressee.toSeq ++
      header.transcribers ++ header.translators,
    recordCitations = false
  )

  override def selectedXml(selected: Xml.Element, page: Page): Xml.Element =
    if !page.isCollectionDocument then selected
    else if !selected.isNamed("TEI") then selected
    else selected.setChildren(selected.getChildren.filterNot(node =>
      node.asElement.exists(_.isNamed("teiHeader"))
    ))

final class EntityContent(
  kind: EntityKind,
  role: Option[String],
  displayName: Option[String],
  override val geo: Option[Geo],
  prepared: Content.Prepared
) extends AuthoredContent(prepared):
  override def entityKind: Option[EntityKind] = Some(kind)
  override def entityRole: Option[String] = role
  override def entityDisplayName: Option[String] = displayName

final class MarkupContent(
  prepared: Content.Prepared
) extends AuthoredContent(prepared)

final class MalformedContent extends Content:
  /** Empty, and a new element per call so a later transform cannot alias pages. */
  override def xml: Xml.Element = Xml.element(XmlElement.Div)
  override def markupBody(
    pageContent: PageContent,
    sectionId: Option[String],
    isTerminal: Boolean
  ): Option[Xml.Element] = None

final class StoreContent(
  val index: StoreIndex.Decoded
) extends Content:
  def pluralTerm: Option[Term] = index.label match
    case IndexLabel.PluralTerm(term) => Some(term)
    case IndexLabel.NoLabel => None
  def selector: Option[String] = index.selector
  def listings: Seq[StoreListing] = index.listings
  def names: Seq[Name] = index.names
  def title: Option[Xml.Element] = index.title
  def description: Option[Xml.Element] = index.description
  def body: Option[Xml.Element] = index.body
  def isCollection: Boolean = index.isCollection
  /** Harvested TEI `@alias`; wrap emits `org.podval.store.Alias`. */
  def alias: Option[String] = index.alias
  def parts: Seq[CollectionPart] = index.parts
  def pageType: PageType = index.pageType

  /** Rejected text is a list even when every name was rejected.
    * Whitespace-only text is neither a name nor a rejection.
    */
  def hasMembershipList: Boolean =
    StoreListing.members(listings).nonEmpty || StoreListing.rejected(listings).nonEmpty

  def resolvedPaths(sourcePath: Path): Seq[Path] =
    StoreListing.members(listings).map: member =>
      sourcePath.resolveStoreFile(member.file, member.selector)

  /** Title, description, and body as stored. No `convertFragment`, no citation hrefs. */
  override val localFeatures: LocalFeatures =
    val marks: NodeFeatures = NodeFeatures.fromElements(
      index.title.toSeq ++ index.description.toSeq ++ index.body.toSeq,
      recordCitations = false
    )
    LocalFeatures(glossary = false, published = marks, teiHeaderOnly = NodeFeatures.empty)

  private var boundChildrenVar: List[Page] = Nil
  def setBoundChildren(children: List[Page]): Unit = boundChildrenVar = children
  def boundChildren: List[Page] = boundChildrenVar

  override def xml: Xml.Element =
    Xml.element(if isCollection then "collection" else "store")

  override def markupBody(
    pageContent: PageContent,
    sectionId: Option[String],
    isTerminal: Boolean
  ): Option[Xml.Element] =
    val prose: Option[Xml.Element] =
      pageContent.source.page.storeProse
        .flatMap(_.content.markupContent(sectionId = None, isTerminal = true))
    val generated: Option[Xml.Element] =
      if !isCollection then None
      else Some(CollectionIndex.generate(pageContent.source.page, this))
    (prose, generated) match
      case (None, other) => other
      case (Some(paragraphs), None) => Some(paragraphs)
      case (Some(paragraphs), Some(table)) =>
        Some(Xml.element(XmlElement.Div).setChildren(Seq(paragraphs, table)))

  def bind(
    page: MarkupPage,
    findBySource: Path => Option[Page]
  ): List[Page] =
    val sourcePath: Path = page.sourcePath.get
    resolvedPaths(sourcePath).zip(StoreListing.members(listings)).toList.flatMap: (resolved, member) =>
      findBySource(resolved) match
        case None =>
          page.site.error(sourcePath, PageErrorKind.Unresolved, s"unresolved store include '${member.file.name}'")
          None
        case Some(child) =>
          Some(child)

  def reportUnlisted(page: MarkupPage, allPages: Seq[Page]): Unit =
    val sourcePath: Path = page.sourcePath.get
    // Not the indexed directory: `manual/index` does not prefix `manual/about.md`.
    val indexed: Seq[String] = sourcePath.path
    val listed: Set[Path] = resolvedPaths(sourcePath).toSet
    allPages.foreach: extra =>
      extra.sourcePath.foreach: extraSource =>
        if StoreContent.isUnlisted(extraSource, sourcePath, indexed, listed) &&
           !CollectionIndex.isTranslation(extra) &&
           !CollectionIndex.isReading(extra) then
          page.site.error(
            extraSource,
            PageErrorKind.NotInStore,
            s"not listed in store $sourcePath"
          )

object StoreContent:
  def selectorHops(
    indexed: Seq[String],
    selectors: Seq[String],
    childSources: Seq[Seq[String]],
    isAuthoredDirectory: Seq[String] => Boolean
  ): Set[Seq[String]] =
    selectors.distinct.flatMap: sel =>
      Path.selectorSegment(Some(sel), indexed).flatMap: segment =>
        val hop: Seq[String] = indexed :+ segment
        Option.when(childSources.exists(_.startsWith(hop)) && !isAuthoredDirectory(hop))(hop)
    .toSet

  private def isUnlisted(
    extraSource: Path,
    storeSource: Path,
    indexed: Seq[String],
    listed: Set[Path]
  ): Boolean =
    extraSource != storeSource &&
    extraSource.path.startsWith(indexed) &&
    !listed.contains(extraSource) &&
    !listed.exists(listedSource =>
      extraSource.path.startsWith(listedSource.path) && extraSource.path.length > listedSource.path.length
    )

final class EntityListsContent(
  val title: Option[Xml.Element],
  val index: EntityListSpec.Decoded
) extends Content:
  override def xml: Xml.Element = Xml.element("entityLists")

  override def markupBody(
    pageContent: PageContent,
    sectionId: Option[String],
    isTerminal: Boolean
  ): Option[Xml.Element] =
    val generated: Xml.Element = EntityLists.generate(pageContent.source.page, index)
    pageContent.source.page.inlineListProse match
      case None => Some(generated)
      case Some(detached) => Some(proseThenList(detached, generated))

  /** List hrefs are already published paths. The file is resolved here, at write, from the catalog page. */
  private def proseThenList(detached: PageSource, generated: Xml.Element): Xml.Element =
    val prose: PageContent = detached.content
    val heading: Option[Xml.Element] =
      prose.title.orElse(prose.frontMatter.title.map(text => Xml.element(XmlElement.H1).setText(text)))
    val body: Option[Xml.Element] = prose.markupContent(sectionId = None, isTerminal = true)
    Xml.element(XmlElement.Div).setChildren(heading.toSeq ++ body.toSeq :+ generated)
