package org.podval.tools.publish.markup

import org.podval.tools.publish.util.IdGenerator
import org.podval.xml.{CssClass, Xml, XmlElement}

final class Section(
  val id: String,
  val title: String,
  sections: Seq[Section]
) extends Sections(sections):
  override def toString: String = id
  
  sections.foreach(_.setParent(this))

  private var parentVar: Option[Section] = None
  def setParent(parent: Section): Unit = parentVar = Some(parent)
  def parent: Option[Section] = parentVar
  
  lazy val depth: Int = parentVar.fold(0)(_.depth + 1)

  lazy val path: Seq[Section] = parent.fold(Seq(this))(p => p.path :+ this)

object Section:
  private object SectionClass extends CssClass("section")
  object HeadingClass extends CssClass("heading")
  object AnchorClass extends CssClass("anchor")
  object LinkClass extends CssClass("link")

  def mark(element: Xml.Element): Xml.Element =
    require(element.isElement(XmlElement.Div))
    element.add(SectionClass)

  def markHeading(header: Xml.Element): Xml.Element =
    header.add(HeadingClass)

  // Stamp `heading` on the first matching child and `section` on the div.
  def markHeaded(div: Xml.Element, isHeader: Xml.Element => Boolean): Xml.Element =
    if !div.isElement(XmlElement.Div) then div
    else
      var found: Boolean = false
      val children: Xml.Nodes = div.getChildren.map: node =>
        node.asElement match
          case Some(el) if !found && isHeader(el) =>
            found = true
            markHeading(el)
          case _ => node
      if found then mark(div.setChildren(children)) else div

  def is(element: Xml.Element): Boolean =
    element.isElement(XmlElement.Div) && element.has(SectionClass)

  def heading(section: Xml.Element): Option[Xml.Element] =
    section.childElements.find(_.has(HeadingClass))

  def isPermalink(element: Xml.Element): Boolean =
    element.has(AnchorClass) || element.has(LinkClass)

  // Copy xml:id, ensure a section id, attach permalinks. Markup-independent IR.
  def normalize(element: Xml.Element, ids: IdGenerator): Xml.Element =
    var result: Xml.Element = element.copyXmlId
    if is(result) then
      if result.getId.isEmpty then
        val slug: Option[String] =
          heading(result).map(headingText).map(IdGenerator.toId).filter(_.nonEmpty)
        result = result.setId(slug.getOrElse(ids.generate()))
      result = addPermalink(result)
    result

  def headingText(header: Xml.Element): String =
    textBesideTips(header, dropWhitespace = true).trim

  // A hover tip is not the title. Whitespace-only nodes are dropped only on the heading
  // itself, as the old direct-child filter did. Nested spaces stay.
  private def textBesideTips(element: Xml.Element, dropWhitespace: Boolean): String =
    element.getChildren.map:
      case node if dropWhitespace && node.isWhitespace => ""
      case node if node.asElement.exists(el => el.has(AnchorClass) || PlainText.isTip(el)) => ""
      case node =>
        node.asElement match
          case Some(el) => textBesideTips(el, dropWhitespace = false)
          case None => node.getText
    .mkString

  def addPermalink(element: Xml.Element): Xml.Element =
    if !is(element) then element else
      val id: Option[String] = element.getId.filter(_.nonEmpty)
      val header: Option[Xml.Element] = heading(element)
      (id, header) match
        case (Some(id), Some(header)) if !permalinksAttached(header) =>
          element.setChildren(element.getChildren.map: node =>
            if node.asElement.contains(header) then addLinks(header, id) else node
          )
        case _ =>
          element

  private def permalinksAttached(header: Xml.Element): Boolean =
    header.childElements.exists(_.has(AnchorClass))

  // AsciiDoctor sectanchors + sectlinks: hover §, heading text is a self-link.
  // If the heading already contains an <a> (e.g. a glossary term), only add the hover anchor.
  def addLinks(header: Xml.Element, id: String): Xml.Element =
    val href: String = s"#$id"
    val anchor: Xml.Element = Xml
      .element(XmlElement.A)
      .add(AnchorClass)
      .setHref(href)
      .set("aria-hidden", "true")
    val children: Xml.Nodes =
      if containsAnchor(header) then Seq(anchor) ++ header.getChildren
      else
        val link: Xml.Element = Xml
          .element(XmlElement.A)
          .add(LinkClass)
          .setHref(href)
          .setChildren(header.getChildren)
        Seq(anchor, link)
    header.setChildren(children)

  private def containsAnchor(element: Xml.Element): Boolean =
    element.getChildren.exists: node =>
      node.asElement.exists(child => child.isA || containsAnchor(child))


