package org.podval.tools.publish.markup

import org.podval.metadata.{Language, Name}
import org.podval.tools.publish.site.Path
import org.podval.xml.{Xml, XmlAttribute, XmlCodec, XmlTag}
import XmlCodec.given
import zio.blocks.schema.{Modifier, Schema}

/** TEI `store` / `collection`. `hrefs` are `<file>` names.
  * Bind (before wrap) and wrap (`StoreTree`) read this; header chrome and collection
  * listings use the wrapped tree. Collection `part`s and `pageType` feed `CollectionIndex`. */
@Modifier.config(XmlCodec.IgnoreUnknown, "")
final case class StoreIndex(
  ref: Option[String] = None,
  plural: Boolean = false,
  n: Option[String] = None,
  alias: Option[String] = None,
  @Modifier.rename("pageType") pageTypeName: Option[String] = None,
  names: Seq[Name] = Seq.empty,
  @Modifier.rename("title") titles: Seq[Xml.Element] = Seq.empty,
  @Modifier.rename("abstract") description: Option[Xml.Element] = None,
  body: Option[Xml.Element] = None,
  parts: Seq[CollectionPart] = Seq.empty,
  axis: Option[StoreIndex.Axis] = None,
  @Modifier.transient() hrefs: Seq[String] = Seq.empty,
  @Modifier.transient() hrefSelectors: Seq[Option[String]] = Seq.empty,
  @Modifier.transient() rejectedFiles: Seq[String] = Seq.empty,
  // Tag field: the wrapper is `<collection>` or `<store>`.
  isCollection: Boolean = false
) derives CanEqual:
  def selector: Option[String] = axis.flatMap(_.selector)

  def pageType: PageType = PageType.parse(pageTypeName)

  def title: Option[Xml.Element] = StoreIndex.selectTitle(titles)

  def displayName(lang: String): Option[String] = StoreIndex.displayName(names, lang)

object StoreIndex:
  final case class Decoded(
    label: IndexLabel,
    n: Option[String],
    alias: Option[String],
    pageTypeName: Option[String],
    names: Seq[Name],
    titles: Seq[Xml.Element],
    description: Option[Xml.Element],
    body: Option[Xml.Element],
    parts: Seq[CollectionPart],
    axis: Option[Axis],
    hrefs: Seq[String],
    hrefSelectors: Seq[Option[String]],
    rejectedFiles: Seq[String],
    isCollection: Boolean
  ) derives CanEqual:
    def selector: Option[String] = axis.flatMap(_.selector)
    def pageType: PageType = PageType.parse(pageTypeName)
    def title: Option[Xml.Element] = StoreIndex.selectTitle(titles)
    def displayName(lang: String): Option[String] = StoreIndex.displayName(names, lang)

  def selectTitle(titles: Seq[Xml.Element]): Option[Xml.Element] =
    val nonempty: Seq[Xml.Element] = titles.filter(_.getText.trim.nonEmpty)
    nonempty.find(_.get(XmlAttribute.Type).contains("main")).orElse(nonempty.headOption)

  def displayName(names: Seq[Name], lang: String): Option[String] =
    names.find(_.languageSpec.language.exists(_.name == lang)).orElse(names.headOption).map(_.name)

  def decoded(raw: StoreIndex, label: IndexLabel): Decoded =
    Decoded(
      label = label,
      n = raw.n,
      alias = raw.alias,
      pageTypeName = raw.pageTypeName,
      names = raw.names,
      titles = raw.titles,
      description = raw.description,
      body = raw.body,
      parts = raw.parts,
      axis = raw.axis,
      hrefs = raw.hrefs,
      hrefSelectors = raw.hrefSelectors,
      rejectedFiles = raw.rejectedFiles,
      isCollection = raw.isCollection
    )

  @Modifier.config(XmlCodec.Element, "by")
  @Modifier.config(XmlCodec.IgnoreUnknown, "")
  final case class Axis(
    selector: Option[String] = None
  ) derives CanEqual

  object Axis:
    given schema: Schema[Axis] = Schema.derived

  given schema: Schema[StoreIndex] = Schema.derived

  private val rootTag: XmlTag[Boolean] = XmlTag(
    isCollection => if isCollection then "collection" else "store",
    {
      case "collection" => Some(true)
      case "store" => Some(false)
      case _ => None
    },
    Seq("store", "collection")
  )

  private val derivedCodec: XmlCodec[StoreIndex] =
    XmlCodec.derived[StoreIndex, Boolean]("isCollection", rootTag)

  val codec: XmlCodec[StoreIndex] = new XmlCodec[StoreIndex]:
    override def elementName: String = derivedCodec.elementName

    override def elementNameOf(value: StoreIndex): String = derivedCodec.elementNameOf(value)

    override def unsafeDecode(element: Xml.Element): StoreIndex =
      val (hrefs: Seq[String], hrefSelectors: Seq[Option[String]], rejectedFiles: Seq[String]) =
        listedFiles(element)
      derivedCodec.unsafeDecode(element).copy(
        hrefs = hrefs,
        hrefSelectors = hrefSelectors,
        rejectedFiles = rejectedFiles
      )

    override def encodeNamed(name: String, value: StoreIndex): Xml.Element =
      val encoded: Xml.Element = derivedCodec.encodeNamed(name, value)
      val accepted: Seq[(String, Option[String])] =
        value.hrefs.zip(value.hrefSelectors).filter((href, _) => href.nonEmpty)
      if accepted.isEmpty then encoded
      else
        // The derived catalog <by> has no <file>. Filling it would put a later
        // run ahead of a leading unsuffixed <file>.
        val kept: Seq[Xml.Node] = encoded.getChildren.filterNot: node =>
          node.asElement.exists(el => el.isNamed("by") && el.childrenNamed("file").isEmpty)
        val runs: List[(Option[String], List[String])] =
          accepted.foldLeft(List.empty[(Option[String], List[String])]):
            case ((selector, hrefs) :: earlier, (href, next)) if next == selector =>
              (selector, href :: hrefs) :: earlier
            case (earlier, (href, selector)) =>
              (selector, List(href)) :: earlier
        val appended: Seq[Xml.Node] = runs.reverse.flatMap: (selector, hrefsRev) =>
          val files: Seq[Xml.Node] = hrefsRev.reverse.map(href => Xml.element("file").setText(href))
          selector match
            case Some(selectorName) =>
              Seq(Xml.element("by").set("selector", selectorName).setChildren(files))
            case None =>
              files
        val (leading, atBy) = appended.span(node => !node.asElement.exists(_.isNamed("by")))
        val firstBy: Option[String] = atBy.headOption.flatMap(_.asElement).flatMap(_.get("selector"))
        // The axis is the first <by>. A later run of the same selector is a second
        // <by>, so it must not suppress this empty axis element.
        val withAxis: Seq[Xml.Node] = value.selector match
          case Some(selectorName) if !firstBy.contains(selectorName) =>
            val emptyBy: Xml.Element = Xml.element("by").set("selector", selectorName)
            if atBy.isEmpty then appended :+ emptyBy else leading ++ (emptyBy +: atBy)
          case _ =>
            appended
        encoded.setChildren(kept ++ withAxis)

  // Include elements contribute nothing. Empty text is not a member.
  // A slash, `.`, or `..` is rejected, not resolved.
  private def listedFiles(element: Xml.Element): (Seq[String], Seq[Option[String]], Seq[String]) =
    val found: Seq[(String, Option[String])] =
      element.gatherWithContext(
        gatherElement = (el, by) =>
          if el.isNamed("file") then
            val text: String = el.getChildren.flatMap(_.asAtom).mkString.trim
            Option.when(text.nonEmpty):
              val selector: Option[String] = by.flatMap(_.get("selector")).map(_.trim).filter(_.nonEmpty)
              (text, selector)
          else None,
        isContext = _.isNamed("by"),
        stopAtCode = false
      )
    val (rejected, accepted) = found.partition((text, _) => !Path.safeSegment(text))
    (accepted.map(_._1), accepted.map(_._2), rejected.map(_._1))

  def apply(xml: Xml.Element): Option[StoreIndex] =
    Option.when(TeiMarkup.isStoreRoot(xml)):
      val decoded: StoreIndex = codec.unsafeDecode(xml)
      val mergedNames: Seq[Name] =
        if decoded.names.nonEmpty then decoded.names
        else decoded.n.map(_.trim).filter(_.nonEmpty).map(Name(_, Language.Spec.empty)).toSeq
      decoded.copy(
        names = mergedNames,
        description = decoded.description.filter(_.getChildren.nonEmpty),
        body = decoded.body.filter(_.getChildren.nonEmpty)
      )
