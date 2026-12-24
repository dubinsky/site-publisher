package org.podval.tools.publish.markup

import org.podval.xml.{CssClass, Xml, XmlElement}

final class WikiBlock(
  val id: String
)

object WikiBlock:
  private object BlockClass extends CssClass("wiki-block")

  def is(element: Xml.Element): Boolean = element.has(BlockClass)

  def mark(element: Xml.Element, id: String, errorReporter: PageErrorReporter): Xml.Element =
    element.getId match
      case Some(idExisting) =>
        errorReporter.error(
          kind = PageErrorKind.Duplicate,
          message = s"Block id '$id' conflicts with existing id '$idExisting'"
        )
        val anchor: Xml.Element = Xml.element(XmlElement.A).add(BlockClass).setId(id)
        element.setChildren(element.getChildren :+ anchor)
      case None =>
        element.add(BlockClass).setId(id)
