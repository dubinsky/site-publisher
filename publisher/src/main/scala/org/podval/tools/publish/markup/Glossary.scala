package org.podval.tools.publish.markup

import org.podval.tools.publish.util.IdGenerator
import org.podval.xml.{CssClass, Xml, XmlElement}

// Details of the glossary internal representation.
// Markup processors convert their HTML into this shape; definitions() does not
// know about AsciiDoc `div.dlist.glossary` wrappers or empty `<a id>` term anchors.
object Glossary:
  object ListClass extends CssClass("glossary")

  object ItemClass extends CssClass("glossary-item")

  val tip: Tip = Tip("glossary")

  def isList(element: Xml.Element): Boolean = element.has(ListClass)

  def isItem(element: Xml.Element): Boolean = element.has(ItemClass)

  def item(id: Option[String], children: Xml.Nodes): Xml.Element = Xml
    .element(XmlElement.Div)
    .add(ItemClass)
    .setId(id)
    .setChildren(children)

  def entry(explicitId: Option[String], term: Xml.Nodes, definition: Option[Xml.Nodes]): Xml.Element =
    val dt: Xml.Element = Xml.element(XmlElement.Dt).setChildren(term)
    val dd: Option[Xml.Element] = definition.map(nodes => Xml.element(XmlElement.Dd).setChildren(nodes))
    item(termId(explicitId, dt.getText), dt +: dd.toSeq)

  def termId(explicit: Option[String], text: String): Option[String] =
    explicit.orElse:
      val id: String = IdGenerator.toId(text)
      Option.when(id.nonEmpty)(id)

  def definitions(
    xml: Xml.Element
  ): Map[String, Xml.Nodes] =
    xml.gather(element =>
      for
        id <- element.getId
        if isItem(element)
        nodes <- definitionNodes(element)
      yield id -> nodes
    ).toMap

  // Direct `dd`, or TagSoup's wrapper `<dl>` around `dt`/`dd` inside a `div`.
  private def definitionNodes(item: Xml.Element): Option[Xml.Nodes] =
    def dds(element: Xml.Element): Seq[Xml.Element] =
      element.childElements.toSeq.flatMap: child =>
        if child.isElement(XmlElement.Dd) then Seq(child) else dds(child)
    dds(item).headOption
      .map(_.getChildren.filterNot(_.isWhitespace))
      .filter(_.nonEmpty)
