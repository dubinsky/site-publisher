package org.podval.tools.publish.markup

import org.podval.metadata.Language
import org.podval.xml.{CssClass, Xml, XmlAttribute, XmlElement}
import java.util.Locale

/** Markup-neutral admonition IR. CSS styles only these classes.
  * Type is `data-type` (lowercase). Optional Obsidian fold is a `<details>`. */
object Admonition:
  private object Class extends CssClass("admonition")
  private object TitleClass extends CssClass("admonition-title")
  
  object TypeAttr extends XmlAttribute("data-type")

  enum Kind(val token: String) derives CanEqual:
    case Note extends Kind("note")
    case Tip extends Kind("tip")
    case Important extends Kind("important")
    case Caution extends Kind("caution")
    case Warning extends Kind("warning")
    case Other(override val token: String) extends Kind(token)
    case Unspecified extends Kind("")

  object Kind:
    private val known: Seq[Kind] = Seq(Note, Tip, Important, Caution, Warning)

    val names: Set[String] = known.iterator.map(_.token).toSet

    def parse(raw: String): Kind =
      val kind: String = raw.trim.toLowerCase(Locale.ROOT)
      if kind.isEmpty then Unspecified
      else known.find(_.token == kind).getOrElse(Other(kind))

    def dataType(kind: Kind): String = kind.token

  def is(element: Xml.Element): Boolean = element.has(Class)

  def isTitle(element: Xml.Element): Boolean = element.has(TitleClass)

  def convert(
    element: Xml.Element,
    isSource: Xml.Element => Boolean
  )(build: Xml.Element => Xml.Element): Xml.Element =
    if !isSource(element) || is(element) then element
    else build(element)

  def make(
    typeName: String,
    title: Option[String],
    body: Xml.Nodes,
    fold: Option[Boolean] = None
  )(using Language.Spec): Xml.Element =
    makeNodes(typeName, title.map(_.trim).filter(_.nonEmpty).map(Xml.text).toSeq, body, fold)

  def makeNodes(
    typeName: String,
    title: Xml.Nodes,
    body: Xml.Nodes,
    fold: Option[Boolean] = None
  )(using Language.Spec): Xml.Element =
    val kind: Kind = Kind.parse(typeName)
    val dataType: String = Kind.dataType(kind)
    // An authored title stays. Empty type is the literal Note, not admonition.note.
    val displayTitle: String = kind match
      case Kind.Unspecified => "Note"
      case Kind.Other(token) => token.head.toUpper.toString + token.tail
      case Kind.Note | Kind.Tip | Kind.Important | Kind.Caution | Kind.Warning =>
        Messages.text("admonition." + dataType)
    val label: Xml.Nodes =
      val authored: Xml.Nodes = title.filterNot(_.isWhitespace)
      if authored.isEmpty then Seq(Xml.text(displayTitle)) else authored
    val titleElement: Xml.Element = fold match
      case Some(_) => Xml.element("summary").add(TitleClass).setChildren(label)
      case None => Xml.element(XmlElement.Div).add(TitleClass).setChildren(label)
    val children: Xml.Nodes = titleElement +: body.filterNot(_.isWhitespace)
    val element: Xml.Element = fold match
      case Some(true) => Xml.element("details").set("open", "open")
      case Some(false) => Xml.element("details")
      case None => Xml.element(XmlElement.Div)
    element.add(Class).set(TypeAttr, dataType).setChildren(children)
