package org.podval.tools.publish.markup

import org.podval.metadata.Language
import org.podval.xml.{CssClass, Xml, XmlAttribute, XmlElement}

/** Markup-neutral admonition IR. CSS styles only these classes.
  * Type is `data-type` (lowercase). Optional Obsidian fold is a `<details>`. */
object Admonition:
  private object Class extends CssClass("admonition")
  private object TitleClass extends CssClass("admonition-title")
  
  object TypeAttr extends XmlAttribute("data-type")

  enum Kind derives CanEqual:
    case Note, Tip, Important, Caution, Warning
    case Other(token: String)
    case Unspecified

  object Kind:
    val names: Set[String] = Set("note", "tip", "important", "caution", "warning")

    def parse(raw: String): Kind =
      val kind: String = raw.trim.toLowerCase
      if kind.isEmpty then Unspecified
      else kind match
        case "note" => Note
        case "tip" => Tip
        case "important" => Important
        case "caution" => Caution
        case "warning" => Warning
        case other => Other(other)

    def dataType(kind: Kind): String = kind match
      case Note => "note"
      case Tip => "tip"
      case Important => "important"
      case Caution => "caution"
      case Warning => "warning"
      case Other(token) => token
      case Unspecified => ""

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
    val kind: Kind = Kind.parse(typeName)
    val dataType: String = Kind.dataType(kind)
    // An authored title stays. Empty type is the literal Note, not admonition.note.
    val displayTitle: String = kind match
      case Kind.Unspecified => "Note"
      case Kind.Other(token) => token.head.toUpper.toString + token.tail
      case Kind.Note | Kind.Tip | Kind.Important | Kind.Caution | Kind.Warning =>
        Messages.text("admonition." + dataType)
    val label: String = title.map(_.trim).filter(_.nonEmpty).getOrElse(displayTitle)
    val titleElement: Xml.Element = fold match
      case Some(_) => Xml.element("summary").add(TitleClass).setText(label)
      case None => Xml.element(XmlElement.Div).add(TitleClass).setText(label)
    val children: Xml.Nodes = titleElement +: body.filterNot(_.isWhitespace)
    val element: Xml.Element = fold match
      case Some(true) => Xml.element("details").set("open", "open")
      case Some(false) => Xml.element("details")
      case None => Xml.element(XmlElement.Div)
    element.add(Class).set(TypeAttr, dataType).setChildren(children)
