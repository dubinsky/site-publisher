package org.podval.tools.publish.markup

import org.podval.xml.{CssClass, Xml, XmlElement}

/** Markup-neutral aside IR. CSS styles only these classes.
  * Untyped auxiliary content (`<aside class="aside">`), optional title. */
object Aside:
  private object Class extends CssClass("aside")
  private object TitleClass extends CssClass("aside-title")

  def is(element: Xml.Element): Boolean =
    element.isElement(XmlElement.Aside) && element.has(Class)

  def isTitle(element: Xml.Element): Boolean = element.has(TitleClass)

  def convert(
    element: Xml.Element,
    isSource: Xml.Element => Boolean
  )(build: Xml.Element => Xml.Element): Xml.Element =
    if !isSource(element) || is(element) then element
    else build(element)

  def make(title: Option[String], body: Xml.Nodes): Xml.Element =
    val titleElement: Option[Xml.Element] = title.map(_.trim).filter(_.nonEmpty).map: label =>
      Xml.element(XmlElement.Div).add(TitleClass).setText(label)
    Xml
      .element("aside")
      .add(Class)
      .setChildren(titleElement.toSeq ++ body.filterNot(_.isWhitespace))

  def normalize(element: Xml.Element): Xml.Element =
    if !element.isElement(XmlElement.Aside) || is(element)
    then element
    else element.add(Class)
