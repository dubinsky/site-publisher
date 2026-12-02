package org.podval.tools.publish.markup

import org.podval.metadata.{Language, Name}
import org.podval.tools.publish.site.Path
import org.podval.xml.{Xml, XmlAttribute, XmlCodec, XmlTag}
import XmlCodec.given
import zio.blocks.schema.{Modifier, Schema}

/** TEI `store` / `collection`. `hrefs` are `<file>` paths; legacy `xi:include` still decodes.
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
  @Modifier.transient() hrefs: Seq[StoreIndex.Href] = Seq.empty,
  // Tag field: the wrapper is `<collection>` or `<store>`.
  isCollection: Boolean = false
) derives CanEqual:
  def selector: Option[String] = axis.flatMap(_.selector)

  def pageType: PageType = PageType.parse(pageTypeName)

  def title: Option[Xml.Element] =
    val nonempty: Seq[Xml.Element] = titles.filter(_.getText.trim.nonEmpty)
    nonempty.find(_.get(XmlAttribute.Type).contains("main")).orElse(nonempty.headOption)

  def displayName(lang: String): Option[String] =
    names.find(_.languageSpec.language.exists(_.name == lang)).orElse(names.headOption).map(_.name)

object StoreIndex:
  /** `<file>` text is indexed-directory-relative. An `xi:include` href stays parent-relative. */
  enum Href derives CanEqual:
    case File(value: String)
    case Include(value: String)

    def text: String = this match
      case File(value) => value
      case Include(value) => value

    def resolve(source: Path): Path = this match
      case File(value) => source.resolveStoreFile(value)
      case Include(value) => source.resolveFrom(value)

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
      derivedCodec.unsafeDecode(element).copy(hrefs = listedPaths(element))

    override def encodeNamed(name: String, value: StoreIndex): Xml.Element =
      val encoded: Xml.Element = derivedCodec.encodeNamed(name, value)
      val files: Seq[Xml.Element] = value.hrefs.filter(_.text.nonEmpty).map: href =>
        Xml.element("file").setText(href.text)
      if files.isEmpty then encoded else encoded.setChildren(encoded.getChildren ++ files)

  // A `file` element contributes its text. An include element contributes `@href`. Both are kept.
  private def listedPaths(element: Xml.Element): Seq[Href] =
    element.gather(
      el =>
        if el.isNamed("file") then
          val text: String = el.getChildren.flatMap(_.asAtom).mkString.trim
          Option.when(text.nonEmpty)(Href.File(text))
        else if el.isInclude then
          el.get(XmlAttribute.Href).map(_.trim).filter(_.nonEmpty).map(Href.Include(_))
        else None,
      stopAtCode = false
    )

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
