package org.podval.tools.publish.markup

import org.podval.xml.{CssClass, Xml, XmlElement}

/** Wraps layout tables in `<div class="table-scroll">` so narrow viewports scroll without breaking table semantics. */
object TableScroll:
  object Class extends CssClass("table-scroll")

  def wrap(
    root: Xml.Element,
    isLayoutTable: Xml.Element => Boolean
  ): Xml.Element =
    def loop(element: Xml.Element, inScroll: Boolean): Xml.Element =
      if PlainText.isTip(element) then element
      else
        val alreadyScroll: Boolean = inScroll || element.has(Class)
        val rewritten: Xml.Element = element.setChildren(element.getChildren.flatMap: node =>
          node.asElement match
            case Some(child) if PlainText.isTip(child) =>
              Seq(child)
            case Some(child) if isLayoutTable(child) && !alreadyScroll =>
              Seq(Xml.element(XmlElement.Div).add(Class).setChildren(Seq(loop(child, inScroll = true))))
            case Some(child) =>
              Seq(loop(child, alreadyScroll))
            case None =>
              Seq(node)
        )
        rewritten
    loop(root, inScroll = false)
