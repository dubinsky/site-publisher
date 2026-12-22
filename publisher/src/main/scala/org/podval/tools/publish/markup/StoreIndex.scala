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

  // `@Modifier.transient` does not hide the field from `Schema.derived`. Not an XML codec.
  given schema: Schema[StoreListing] = Schema[Unit].transform(
    to = _ => throw IllegalArgumentException("StoreListing is transient"),
    from = _ => throw IllegalArgumentException("StoreListing is transient")
  )

/** TEI `store` / `collection`. `listings` are `<file>` names.
  * Collection `part`s and `pageType` feed `CollectionIndex`. */
@Modifier.config(XmlCodec.IgnoreUnknown, "")
final case class StoreIndex(
  ref: Option[String] = None,
  plural: Boolean = false,
  n: Option[String] = None,
  alias: Option[String] = None,
  @Modifier.transient() parsedAlias: StoreIndex.ParsedAlias = StoreIndex.ParsedAlias.Absent,
  @Modifier.config(XmlCodec.Attribute, "")
  pageType: PageType = PageType.Manuscript,
  names: Seq[Name] = Seq.empty,
  @Modifier.rename("title") titles: Seq[Xml.Element] = Seq.empty,
  @Modifier.rename("abstract") description: Option[Xml.Element] = None,
  body: Option[Xml.Element] = None,
  parts: Seq[CollectionPart] = Seq.empty,
  axis: Option[StoreIndex.Axis] = None,
  @Modifier.transient() listings: Seq[StoreListing] = Seq.empty,
  @Modifier.transient() parsedSelector: StoreIndex.ParsedSelector = StoreIndex.ParsedSelector.Absent,
  // Bad `<by>` texts other than the axis element. The axis text is `parsedSelector`.
  @Modifier.transient() laterSelectorFailures: Seq[String] = Seq.empty,
  // Tag field: the wrapper is `<collection>` or `<store>`.
  isCollection: Boolean = false
) derives CanEqual, Schema:
  def selector: Option[StoreFile] = axis.flatMap(_.selector)

  def displayName(lang: String): Option[String] = StoreIndex.displayName(names, lang)

object StoreIndex:
  def selectTitle(titles: Seq[Xml.Element]): Option[Xml.Element] =
    val nonempty: Seq[Xml.Element] = titles.filter(_.getText.trim.nonEmpty)
    nonempty.find(_.get(XmlAttribute.Type).contains("main")).orElse(nonempty.headOption)

  def displayName(names: Seq[Name], lang: String): Option[String] =
    names.find(_.languageSpec.language.exists(_.name == lang)).orElse(names.headOption).map(_.name)

  @Modifier.config(XmlCodec.Element, "by")
  @Modifier.config(XmlCodec.IgnoreUnknown, "")
  final case class Axis(
    @Modifier.transient() selector: Option[StoreFile] = None
  ) derives CanEqual, Schema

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

  private val derivedCodec: XmlCodec[StoreIndex] =
    XmlCodec.derived[StoreIndex, Boolean]("isCollection", rootTag)

  private val decodedCodec: XmlCodec[StoreIndex] =
    derivedCodec.transformDecode(fillDecoded, identity)

  val codec: XmlCodec[StoreIndex] = new XmlCodec[StoreIndex]:
    override def elementName: String = decodedCodec.elementName

    override def elementNameOf(value: StoreIndex): String = decodedCodec.elementNameOf(value)

    override def unsafeDecode(element: Xml.Element): StoreIndex =
      decodedCodec.unsafeDecode(element)

    override def encodeNamed(name: String, value: StoreIndex): Xml.Element =
      val derived: Xml.Element = derivedCodec.encodeNamed(name, value)
      val encoded: Xml.Element =
        if value.pageType != PageType.Manuscript then derived
        else derived.setAttributes(derived.getAttributes.filterNot((attr, _) => attr.localName == "pageType"))
      val accepted: Seq[StoreListing.Member] = StoreListing.members(value.listings)
      if accepted.isEmpty then
        value.selector match
          case Some(file) =>
            val children: Seq[Xml.Node] = encoded.getChildren.map: node =>
              node.asElement match
                case Some(el) if el.isNamed("by") && el.childrenNamed("file").isEmpty =>
                  el.set("selector", file.name)
                case _ => node
            encoded.setChildren(children)
          case None => encoded
      else
        // The derived catalog <by> has no <file>. Filling it would put a later
        // run ahead of a leading unsuffixed <file>.
        val kept: Seq[Xml.Node] = encoded.getChildren.filterNot: node =>
          node.asElement.exists(el => el.isNamed("by") && el.childrenNamed("file").isEmpty)
        val runs: List[(Option[StoreFile], List[StoreFile])] =
          accepted.foldLeft(List.empty[(Option[StoreFile], List[StoreFile])]):
            case ((selector, hrefs) :: earlier, member) if member.selector == selector =>
              (selector, member.file :: hrefs) :: earlier
            case (earlier, member) =>
              (member.selector, List(member.file)) :: earlier
        val appended: Seq[Xml.Node] = runs.reverse.flatMap: (selector, hrefsRev) =>
          val files: Seq[Xml.Node] = hrefsRev.reverse.map(file => Xml.element("file").setText(file.name))
          selector match
            case Some(selected) =>
              Seq(Xml.element("by").set("selector", selected.name).setChildren(files))
            case None =>
              files
        val (leading, atBy) = appended.span(node => !node.asElement.exists(_.isNamed("by")))
        val firstBy: Option[String] = atBy.headOption.flatMap(_.asElement).flatMap(_.getNonEmpty("selector"))
        // The axis is the first <by>. A later run of the same selector is a second
        // <by>, so it must not suppress this empty axis element.
        val withAxis: Seq[Xml.Node] = value.selector.map(_.name) match
          case Some(selectorName) if !firstBy.contains(selectorName) =>
            val emptyBy: Xml.Element = Xml.element("by").set("selector", selectorName)
            if atBy.isEmpty then appended :+ emptyBy else leading ++ (emptyBy +: atBy)
          case _ =>
            appended
        encoded.setChildren(kept ++ withAxis)

  private[publish] enum ParsedSelector derives CanEqual:
    case Absent
    case Good(file: StoreFile)
    case Bad(text: String)

  private[publish] object ParsedSelector:
    given schema: Schema[ParsedSelector] = Schema[Unit].transform(
      to = _ => throw IllegalArgumentException("ParsedSelector is transient"),
      from = _ => throw IllegalArgumentException("ParsedSelector is transient")
    )

  private[publish] enum ParsedAlias derives CanEqual:
    case Absent
    case Good(file: StoreFile)
    case Bad(text: String)

  private[publish] object ParsedAlias:
    given schema: Schema[ParsedAlias] = Schema[Unit].transform(
      to = _ => throw IllegalArgumentException("ParsedAlias is transient"),
      from = _ => throw IllegalArgumentException("ParsedAlias is transient")
    )

  private def fillDecoded(element: Xml.Element, raw: StoreIndex): StoreIndex =
    val axisElement: Option[Xml.Element] =
      element.childElements.find(_.isNamed("by"))
    val parsed: ParsedSelector = parseSelector(axisElement.flatMap(_.getNonEmpty("selector")))
    val axis: Option[Axis] = parsed match
      case ParsedSelector.Good(file) => Some(Axis(Some(file)))
      case ParsedSelector.Absent | ParsedSelector.Bad(_) => None
    // Not by text: a second `<by>` with the same bad selector still counts.
    val laterFailures: Seq[String] = element.gather(
      gatherElement = el =>
        if !el.isNamed("by") || axisElement.exists(_ eq el) then None
        else parseSelector(el.getNonEmpty("selector")) match
          case ParsedSelector.Bad(text) => Some(text)
          case ParsedSelector.Absent | ParsedSelector.Good(_) => None,
      stopAtCode = false
    ).distinct
    val parsedAlias: ParsedAlias =
      raw.alias.map(_.trim).filter(_.nonEmpty) match
        case None => ParsedAlias.Absent
        case Some(text) =>
          StoreFile.parse(text) match
            case Left(rejected) => ParsedAlias.Bad(rejected)
            case Right(file) =>
              Files.nameAndExtension(file.name) match
                case (_, Some(_)) => ParsedAlias.Bad(file.name)
                case (_, None) => ParsedAlias.Good(file)
    raw.copy(
      axis = axis,
      parsedSelector = parsed,
      parsedAlias = parsedAlias,
      listings = listedFiles(element),
      laterSelectorFailures = laterFailures
    )

  // `StoreFile.parse` does not trim. Empty after trim is absent, not an error.
  private def parseSelector(raw: Option[String]): ParsedSelector =
    raw.map(_.trim).filter(_.nonEmpty) match
      case None => ParsedSelector.Absent
      case Some(text) =>
        StoreFile.parse(text) match
          case Right(file) => ParsedSelector.Good(file)
          case Left(rejected) => ParsedSelector.Bad(rejected)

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
                case ParsedSelector.Good(selector) => StoreListing.Member(file, Some(selector))
                case ParsedSelector.Absent => StoreListing.Member(file, None)
                case ParsedSelector.Bad(selector) => StoreListing.BadSelector(file, selector)
        else None,
      isContext = _.isNamed("by"),
      stopAtCode = false
    )

  def fromRoot(xml: Xml.Element): StoreIndex =
    val decoded: StoreIndex = codec.unsafeDecode(xml)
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
