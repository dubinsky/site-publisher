package org.podval.tools.publish.page

import org.podval.metadata.{Language, Name, Term}
import org.podval.store.Selector
import org.podval.tools.publish.markup.{CollectionPart, DocumentHeader, EntityKind, EntityListSpec, Footnote, Geo,
  GeoResult, Ids, IndexLabel, Markup, PageErrorKind, PageType, StoreIndex, StoreListing, TeiMarkup,
  Toc, WikiBlocks, XmlRoot}
import org.podval.tools.publish.path.Path
import org.podval.xml.{Xml, XmlAttribute, XmlElement, XmlError}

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

  /** Collection index layout (`html.wide`). */
  final def wide: Boolean = this match
    case _: CollectionContent => true
    case _: PlainStore => false
    case _: DocumentContent => false
    case _: EntityContent => false
    case _: MarkupContent => false
    case _: MalformedContent => false
    case _: EntityListsContent => false

  def listTitle: Option[String] = None

  /** No `ul.page-list`. Collection or entity-lists. */
  final def suppressDirectoryListing: Boolean = this match
    case _: CollectionContent => true
    case _: EntityListsContent => true
    case _: PlainStore => false
    case _: DocumentContent => false
    case _: EntityContent => false
    case _: MarkupContent => false
    case _: MalformedContent => false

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
  def geo: GeoResult = GeoResult.Absent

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
    def recorded(kind: PageErrorKind, detail: String): Boolean =
      source.page.site.errorLog.recorded(source.sourcePath, kind, detail)

    def failXml(error: XmlError): (Option[Xml.Element], Content) =
      val detail: String = s"malformed XML (${source.markup.name})"
      if firstReading && !recorded(PageErrorKind.MalformedXml, detail) then
        source.error(PageErrorKind.MalformedXml, detail, Some(error))
      (None, new MalformedContent)

    XmlRoot.of(xml.getName.localName) match
      case Some(XmlRoot.Store) =>
        val merged: StoreIndex =
          try StoreIndex.fromRoot(xml)
          catch case error: XmlError => return failXml(error)
        val label: IndexLabel =
          resolveLabel(source, merged.ref, merged.plural, authored = merged.names.nonEmpty)
        val axis: StoreAxis = merged.parsedSelector match
          case StoreIndex.ParsedFile.Absent =>
            StoreAxis.Absent
          case StoreIndex.ParsedFile.Bad(text) =>
            StoreAxis.Bad(text)
          case StoreIndex.ParsedFile.Good(file) =>
            source.page.site.terms.forName(file.name) match
              case Some(term) => StoreAxis.Resolved(file, Selector(term.id, term.names))
              case None =>
                val detail: String = s"'${file.name}' is not a selector"
                if firstReading && !recorded(PageErrorKind.UnknownAxis, detail) then
                  source.error(PageErrorKind.UnknownAxis, detail)
                StoreAxis.Unknown(file)
        val store: StoreContent = StoreContent.decoded(merged, label, axis)
        if firstReading then
          (store.title.toSeq ++ store.description.toSeq ++ store.body.toSeq).foreach: fragment =>
            TeiMarkup.reportSourceErrors(fragment, source, namesWithoutRef = true)
          // A re-home parses again with `firstReading` true. Keep the detail the scan stored.
          StoreListing.rejected(store.listings).foreach: text =>
            val detail: String = s"store file '$text' is not a file name"
            if !recorded(PageErrorKind.FileName, detail) then
              source.error(PageErrorKind.FileName, detail)
          val failedSelectors: Seq[String] =
            val axisText: Seq[String] = axis match
              case StoreAxis.Bad(text) => Seq(text)
              case StoreAxis.Absent | StoreAxis.Resolved(_, _) | StoreAxis.Unknown(_) =>
                Seq.empty
            (axisText ++ merged.laterSelectorFailures).distinct
          failedSelectors.foreach: text =>
            val detail: String = s"selector '$text' is not a file name"
            if !recorded(PageErrorKind.FileName, detail) then
              source.error(PageErrorKind.FileName, detail)
          merged.parsedAlias match
            case StoreIndex.ParsedFile.Bad(text) =>
              val detail: String = s"alias '$text' is not a file name"
              if !recorded(PageErrorKind.FileName, detail) then
                source.error(PageErrorKind.FileName, detail)
            case StoreIndex.ParsedFile.Absent | StoreIndex.ParsedFile.Good(_) =>
              ()
          merged.parts.foreach: part =>
            part.file match
              case Left(text) =>
                val detail: String = s"part from '$text' is not a file name"
                if !recorded(PageErrorKind.FileName, detail) then
                  source.error(PageErrorKind.FileName, detail)
              case Right(_) => ()
          merged.pageType match
            case PageType.Unknown(token) =>
              val detail: String = s"unknown pageType '$token'"
              if !recorded(PageErrorKind.UnknownPageType, detail) then
                source.error(PageErrorKind.UnknownPageType, detail)
            case PageType.Book | PageType.Manuscript => ()
        (store.title, store)
      case Some(XmlRoot.EntityList) =>
        val harvested: EntityListSpec.Index =
          try EntityListSpec.fromRoot(xml)
          catch case error: XmlError => return failXml(error)
        val label: IndexLabel =
          resolveLabel(source, harvested.ref, harvested.plural, authored = harvested.title.exists(_.trim.nonEmpty))
        val index: EntityListSpec.Decoded = EntityListSpec.decoded(harvested, label)
        val text: Option[String] = label match
          case IndexLabel.PluralTerm(term) =>
            given Language.Spec = source.languageSpec
            val heading: String = source.page.site.terms.pluralHeading(term.id)
            Option(heading).filter(_.nonEmpty).orElse(index.title.filter(_.nonEmpty))
          // A rejected pair is not a plural heading. An authored title still shows.
          case IndexLabel.NoLabel | IndexLabel.Rejected =>
            index.title.filter(_.nonEmpty)
        val lists: EntityListsContent = new EntityListsContent(
          title = text.map(value => Xml.element(XmlElement.Title).setText(value)),
          index = index
        )
        (lists.title, lists)
      case Some(XmlRoot.Tei) =>
        val header: DocumentHeader = DocumentHeader.fromRoot(xml)
        if firstReading then
          TeiMarkup.reportSourceErrors(xml, source, namesWithoutRef = true)
        val mentions: Seq[NameMention] = NameMentions.harvest(xml)
        val processed: Markup.Processed = source.markup.process(xml, source)
        (processed.title, DocumentContent(header, mentions, PageContent.prepareAuthored(source, processed.body)))
      case Some(XmlRoot.Entity(kind)) =>
        val role: Option[String] = xml.getNonEmpty(XmlAttribute.Role)
        val displayName: Option[String] = entityName(xml, kind)
        val geo: GeoResult =
          if kind != EntityKind.Place then GeoResult.Absent
          else
            val texts: Seq[String] =
              xml.gather(el => Option.when(el.isNamed("geo"))(el.getText.trim)).filter(_.nonEmpty).toSeq
            val parsed: Seq[GeoResult] = texts.map(Geo.parse)
            if firstReading && !source.page.site.errorLog.recorded(source.sourcePath, PageErrorKind.BadGeo) then
              parsed.collectFirst { case GeoResult.Bad(text) => text }.foreach: text =>
                source.error(PageErrorKind.BadGeo, s"bad geo: $text")
            parsed.collectFirst { case GeoResult.Point(point) => point } match
              case Some(point) => GeoResult.Point(point)
              case None =>
                parsed.collectFirst { case GeoResult.Bad(text) => text } match
                  case Some(text) => GeoResult.Bad(text)
                  case None => GeoResult.Absent
        if firstReading then
          TeiMarkup.reportSourceErrors(xml, source, namesWithoutRef = false)
          displayName.foreach: display =>
            val expected: String = expectedEntityFileName(display)
            val id: String = source.sourcePath.fileName
            // `@stable` keeps a published id when the heading differs. `1` matches `@missing`.
            if expected != id && !DocumentHeader.teiFlag(xml.get("stable")) then
              source.error(PageErrorKind.MisnamedEntity, s"should be named '$expected'")
        val processed: Markup.Processed = source.markup.process(xml, source)
        (processed.title, EntityContent(kind, role, displayName, geo, PageContent.prepareAuthored(source, processed.body)))
      case Some(XmlRoot.DocBook) | None =>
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
      if !source.page.site.errorLog.recorded(source.sourcePath, PageErrorKind.BadLabel) then
        source.error(PageErrorKind.BadLabel, text)
      IndexLabel.Rejected
    if plural && ref.isEmpty then reject("plural without ref")
    else ref match
      case None => IndexLabel.NoLabel
      case Some(_) if !plural => reject("ref without plural")
      case Some(_) if authored => reject("ref with names")
      case Some(id) =>
        source.page.site.terms.terms.find(_.id == id) match
          case Some(term) =>
            val spec: Language.Spec = source.languageSpec
            val code: String = spec.language.fold("no language")(_.name)
            if term.plural(spec).isEmpty then reject(s"No plural for term ${term.id} ($code)")
            else IndexLabel.PluralTerm(term)
          case None => reject(s"Unknown term: $id")

  private[publish] def expectedEntityFileName(displayName: String): String =
    displayName.replace(' ', '_')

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
    if !StoreTree.isCollectionDocument(page) then selected
    else if !selected.isNamed("TEI") then selected
    else selected.setChildren(selected.getChildren.filterNot(node =>
      node.asElement.exists(_.isNamed("teiHeader"))
    ))

final class EntityContent(
  kind: EntityKind,
  role: Option[String],
  displayName: Option[String],
  override val geo: GeoResult,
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

sealed abstract class StoreContent(
  val label: IndexLabel,
  val listings: Seq[StoreListing],
  val names: Seq[Name],
  val title: Option[Xml.Element],
  val description: Option[Xml.Element],
  val body: Option[Xml.Element],
  /** Harvested TEI `@alias`. Only `Good` is wrapped as `org.podval.store.Alias`. */
  val alias: StoreIndex.ParsedFile,
  val axis: StoreAxis
) extends Content:
  def isCollection: Boolean = this match
    case _: CollectionContent => true
    case _: PlainStore => false

  def pluralTerm: Option[Term] = label match
    case IndexLabel.PluralTerm(term) => Some(term)
    case IndexLabel.NoLabel | IndexLabel.Rejected => None

  /** Any listing row closes the directory, including a file under a bad selector.
    * A whitespace `<file>` and a file-less `<by>` add no row.
    */
  def hasMembershipList: Boolean = listings.nonEmpty

  def resolvedPaths(sourcePath: Path): Seq[Path] =
    StoreListing.members(listings).map: member =>
      sourcePath.resolveStoreFile(member.file.name, member.selector.map(_.name))

  /** Title, description, and body as stored. No `convertFragment`, no citation hrefs. */
  override val localFeatures: LocalFeatures =
    val marks: NodeFeatures = NodeFeatures.fromElements(
      title.toSeq ++ description.toSeq ++ body.toSeq,
      recordCitations = false
    )
    LocalFeatures(glossary = false, published = marks, teiHeaderOnly = NodeFeatures.empty)

  private var boundChildrenVar: List[Page] = Nil
  def setBoundChildren(children: List[Page]): Unit = boundChildrenVar = children
  def boundChildren: List[Page] = boundChildrenVar

object StoreContent:
  def decoded(raw: StoreIndex, label: IndexLabel, axis: StoreAxis): StoreContent =
    val title: Option[Xml.Element] = StoreIndex.selectTitle(raw.titles)
    if raw.isCollection then
      new CollectionContent(
        label, raw.listings, raw.names, title,
        raw.description, raw.body, raw.parsedAlias, axis,
        raw.parts, raw.pageType
      )
    else
      new PlainStore(
        label, raw.listings, raw.names, title,
        raw.description, raw.body, raw.parsedAlias, axis
      )

final class CollectionContent(
  label: IndexLabel,
  listings: Seq[StoreListing],
  names: Seq[Name],
  title: Option[Xml.Element],
  description: Option[Xml.Element],
  body: Option[Xml.Element],
  alias: StoreIndex.ParsedFile,
  axis: StoreAxis,
  val parts: Seq[CollectionPart],
  val pageType: PageType
) extends StoreContent(label, listings, names, title, description, body, alias, axis):
  override def xml: Xml.Element = Xml.element(XmlRoot.TeiFileRoot.Collection.localName)

  override def markupBody(
    pageContent: PageContent,
    sectionId: Option[String],
    isTerminal: Boolean
  ): Option[Xml.Element] =
    val prose: Option[Xml.Element] =
      pageContent.source.page.storeProse
        .flatMap(_.content.markupContent(sectionId = None, isTerminal = true))
    val generated: Xml.Element = CollectionIndex.generate(pageContent.source.page, this)
    prose match
      case None => Some(generated)
      case Some(paragraphs) =>
        Some(Xml.element(XmlElement.Div).setChildren(Seq(paragraphs, generated)))

final class PlainStore(
  label: IndexLabel,
  listings: Seq[StoreListing],
  names: Seq[Name],
  title: Option[Xml.Element],
  description: Option[Xml.Element],
  body: Option[Xml.Element],
  alias: StoreIndex.ParsedFile,
  axis: StoreAxis
) extends StoreContent(label, listings, names, title, description, body, alias, axis):
  override def xml: Xml.Element = Xml.element(XmlRoot.TeiFileRoot.Store.localName)

  override def markupBody(
    pageContent: PageContent,
    sectionId: Option[String],
    isTerminal: Boolean
  ): Option[Xml.Element] =
    pageContent.source.page.storeProse
      .flatMap(_.content.markupContent(sectionId = None, isTerminal = true))

final class EntityListsContent(
  val title: Option[Xml.Element],
  val index: EntityListSpec.Decoded
) extends Content:
  override def xml: Xml.Element = Xml.element(XmlRoot.TeiFileRoot.EntityLists.localName)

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
    val headingText: Option[String] = prose.authoredTitle
    val heading: Option[Xml.Element] =
      headingText.map(text => Xml.element(XmlElement.H1).setText(text))
    val body: Option[Xml.Element] = prose.markupContent(sectionId = None, isTerminal = true)
    Xml.element(XmlElement.Div).setChildren(heading.toSeq ++ body.toSeq :+ generated)
