package org.podval.tools.publish.markup

import org.podval.metadata.Language
import org.podval.tools.publish.site.Messages
import org.podval.xml.{CssClass, Xml, XmlAttribute, XmlElement}

/** Markup-neutral admonition IR. CSS styles only these classes.
  * Type is `data-type` (lowercase). Optional Obsidian fold is a `<details>`. */
object Admonition:
  private object Class extends CssClass("admonition")
  private object TitleClass extends CssClass("admonition-title")
  
  object TypeAttr extends XmlAttribute("data-type")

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
    val kind: String = typeName.trim.toLowerCase
    // An authored title stays. Empty type is the literal Note, not admonition.note.
    val displayTitle: String =
      if kind.isEmpty then "Note"
      else kind match
        case "note" => Messages.text("admonition.note")
        case "tip" => Messages.text("admonition.tip")
        case "important" => Messages.text("admonition.important")
        case "caution" => Messages.text("admonition.caution")
        case "warning" => Messages.text("admonition.warning")
        case _ => kind.head.toUpper.toString + kind.tail
    val label: String = title.map(_.trim).filter(_.nonEmpty).getOrElse(displayTitle)
    val titleElement: Xml.Element = fold match
      case Some(_) => Xml.element("summary").add(TitleClass).setText(label)
      case None => Xml.element(XmlElement.Div).add(TitleClass).setText(label)
    val children: Xml.Nodes = titleElement +: body.filterNot(_.isWhitespace)
    val element: Xml.Element = fold match
      case Some(true) => Xml.element("details").set("open", "open")
      case Some(false) => Xml.element("details")
      case None => Xml.element(XmlElement.Div)
    element.add(Class).set(TypeAttr, kind).setChildren(children)
