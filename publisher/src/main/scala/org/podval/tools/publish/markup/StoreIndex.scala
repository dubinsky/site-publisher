package org.podval.tools.publish.markup

import org.podval.metadata.{Language, Name}
import org.podval.tools.publish.util.Files
import org.podval.xml.{Xml, XmlAttribute, XmlCodec, XmlTag}
import XmlCodec.given
import zio.blocks.schema.{Modifier, Schema}

enum StoreListing derives CanEqual:
  /** `<file>` that passed `StoreFile.parse`. */
  case Member(file: StoreFile, selector: Option[StoreFile])
  /** `<file>` text that failed `StoreFile.parse`. Not a path. */
  case Rejected(text: String)
  /** Parsed `<file>` whose selector failed `StoreFile.parse`. Not a path.
    * Left out of `rejected()` so the store-file sentence is not used.
    */
  case BadSelector(file: StoreFile, selector: String)

object StoreListing:
  def members(listings: Seq[StoreListing]): Seq[StoreListing.Member] =
    listings.collect { case member: StoreListing.Member => member }

  def rejected(listings: Seq[StoreListing]): Seq[String] =
    listings.collect { case StoreListing.Rejected(text) => text }

/** TEI `store` / `collection`. `listings` are `<file>` names.
  * Collection `part`s and `pageType` feed `CollectionIndex`. */
final case class StoreIndex(
  ref: Option[String] = None,
  plural: Boolean = false,
  n: Option[String] = None,
  parsedAlias: StoreIndex.ParsedFile = StoreIndex.ParsedFile.Absent,
  pageType: PageType = PageType.Manuscript,
  names: Seq[Name] = Seq.empty,
  titles: Seq[Xml.Element] = Seq.empty,
  description: Option[Xml.Element] = None,
  body: Option[Xml.Element] = None,
  parts: Seq[CollectionPart] = Seq.empty,
  axis: Option[StoreIndex.Axis] = None,
  listings: Seq[StoreListing] = Seq.empty,
  parsedSelector: StoreIndex.ParsedFile = StoreIndex.ParsedFile.Absent,
  // Bad `<by>` texts other than the axis element. The axis text is `parsedSelector`.
  laterSelectorFailures: Seq[String] = Seq.empty,
  // Tag field: the wrapper is `<collection>` or `<store>`.
  isCollection: Boolean = false
) derives CanEqual:
  def selector: Option[StoreFile] = axis.flatMap(_.selector)

  def displayName(lang: String): Option[String] = StoreIndex.displayName(names, lang)

object StoreIndex:
  def selectTitle(titles: Seq[Xml.Element]): Option[Xml.Element] =
    val nonempty: Seq[Xml.Element] = titles.filter(_.getText.trim.nonEmpty)
    nonempty.find(_.get(XmlAttribute.Type).contains("main")).orElse(nonempty.headOption)

  def displayName(names: Seq[Name], lang: String): Option[String] =
    names.find(_.languageSpec.language.exists(_.name == lang)).orElse(names.headOption).map(_.name)

  final case class Axis(
    selector: Option[StoreFile] = None
  ) derives CanEqual

  private val rootTag: XmlTag[Boolean] = XmlTag(
    isCollection =>
      if isCollection then XmlRoot.TeiFileRoot.Collection.localName
      else XmlRoot.TeiFileRoot.Store.localName,
    name =>
      XmlRoot.TeiFileRoot.values.find(_.localName == name) match
        case Some(XmlRoot.TeiFileRoot.Collection) => Some(true)
        case Some(XmlRoot.TeiFileRoot.Store) => Some(false)
        case Some(XmlRoot.TeiFileRoot.Document | XmlRoot.TeiFileRoot.EntityLists) => None
        case None => None,
    Seq(XmlRoot.TeiFileRoot.Store.localName, XmlRoot.TeiFileRoot.Collection.localName)
  )

  /** XML shape of `<store>` / `<collection>`. Derived fields are filled after decode. */
  @Modifier.config(XmlCodec.IgnoreUnknown, "")
  private final case class XmlIndex(
    ref: Option[String] = None,
    plural: Boolean = false,
    n: Option[String] = None,
    alias: Option[String] = None,
    @Modifier.config(XmlCodec.Attribute, "")
    pageType: PageType = PageType.Manuscript,
    names: Seq[Name] = Seq.empty,
    @Modifier.rename("title") titles: Seq[Xml.Element] = Seq.empty,
    @Modifier.rename("abstract") description: Option[Xml.Element] = None,
    body: Option[Xml.Element] = None,
    parts: Seq[CollectionPart] = Seq.empty,
    axis: Option[XmlAxis] = None,
    // Tag field: the wrapper is `<collection>` or `<store>`.
    isCollection: Boolean = false
  ) derives CanEqual, Schema

  @Modifier.config(XmlCodec.Element, "by")
  @Modifier.config(XmlCodec.IgnoreUnknown, "")
  private final case class XmlAxis(
    selector: Option[String] = None
  ) derives CanEqual, Schema

  private val xmlCodec: XmlCodec[XmlIndex] =
    XmlCodec.derived[XmlIndex, Boolean]("isCollection", rootTag)

  private[publish] enum ParsedFile derives CanEqual:
    case Absent
    case Good(file: StoreFile)
    case Bad(text: String)

  private def fillDecoded(element: Xml.Element, raw: XmlIndex): StoreIndex =
    val axisElement: Option[Xml.Element] =
      element.childNamed("by")
    val parsed: ParsedFile = parseSelector(raw.axis.flatMap(_.selector))
    val axis: Option[Axis] = parsed match
      case ParsedFile.Good(file) => Some(Axis(Some(file)))
      case ParsedFile.Absent | ParsedFile.Bad(_) => None
    // Not by text: a second `<by>` with the same bad selector still counts.
    val laterFailures: Seq[String] = element.gather(
      gatherElement = el =>
        if !el.isNamed("by") || axisElement.exists(_ eq el) then None
        else parseSelector(el.getNonEmpty("selector")) match
          case ParsedFile.Bad(text) => Some(text)
          case ParsedFile.Absent | ParsedFile.Good(_) => None,
      stopAtCode = false
    ).distinct
    val parsedAlias: ParsedFile =
      raw.alias.map(_.trim).filter(_.nonEmpty) match
        case None => ParsedFile.Absent
        case Some(text) =>
          StoreFile.parse(text) match
            case Left(rejected) => ParsedFile.Bad(rejected)
            case Right(file) =>
              Files.nameAndExtension(file.name) match
                case (_, Some(_)) => ParsedFile.Bad(file.name)
                case (_, None) => ParsedFile.Good(file)
    StoreIndex(
      ref = raw.ref,
      plural = raw.plural,
      n = raw.n,
      parsedAlias = parsedAlias,
      pageType = raw.pageType,
      names = raw.names,
      titles = raw.titles,
      description = raw.description,
      body = raw.body,
      parts = raw.parts.map(parsePart),
      axis = axis,
      listings = listedFiles(element),
      parsedSelector = parsed,
      laterSelectorFailures = laterFailures,
      isCollection = raw.isCollection
    )

  // `StoreFile.parse` does not trim. Empty after trim is absent, not an error.
  private def parseSelector(raw: Option[String]): ParsedFile =
    raw.map(_.trim).filter(_.nonEmpty) match
      case None => ParsedFile.Absent
      case Some(text) =>
        StoreFile.parse(text) match
          case Right(file) => ParsedFile.Good(file)
          case Left(rejected) => ParsedFile.Bad(rejected)

  private def parsePart(part: CollectionPart): CollectionPart =
    StoreFile.parse(part.from) match
      case Right(file) => part.copy(from = file.name)
      case Left(_) => part

  // Include elements contribute nothing. Empty text is not a member.
  // A slash, `.`, or `..` is rejected, not resolved.
  private def listedFiles(element: Xml.Element): Seq[StoreListing] =
    element.gatherWithContext(
      gatherElement = (el, by) =>
        if el.isNamed("file") then
          val text: String = el.getChildren.flatMap(_.asAtom).mkString.trim
          Option.when(text.nonEmpty):
            StoreFile.parse(text) match
              case Left(rejected) => StoreListing.Rejected(rejected)
              case Right(file) => parseSelector(by.flatMap(_.getNonEmpty("selector"))) match
                case ParsedFile.Good(selector) => StoreListing.Member(file, Some(selector))
                case ParsedFile.Absent => StoreListing.Member(file, None)
                case ParsedFile.Bad(selector) => StoreListing.BadSelector(file, selector)
        else None,
      isContext = _.isNamed("by"),
      stopAtCode = false
    )

  def fromRoot(xml: Xml.Element): StoreIndex =
    val decoded: StoreIndex = fillDecoded(xml, xmlCodec.unsafeDecode(xml))
    val mergedNames: Seq[Name] =
      if decoded.names.nonEmpty then decoded.names
      else decoded.n.map(_.trim).filter(_.nonEmpty).map(Name(_, Language.Spec.empty)).toSeq
    decoded.copy(
      names = mergedNames,
      description = decoded.description.filter(_.getChildren.nonEmpty),
      body = decoded.body.filter(_.getChildren.nonEmpty)
    )

  def apply(xml: Xml.Element): Option[StoreIndex] =
    Option.when(XmlRoot.of(xml.getName.localName).contains(XmlRoot.Store))(fromRoot(xml))
