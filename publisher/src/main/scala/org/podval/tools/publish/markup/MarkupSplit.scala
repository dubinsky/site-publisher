package org.podval.tools.publish.markup

import org.podval.xml.Xml

object MarkupSplit:
  def titleAndBody(
    children: Xml.Nodes,
    isTitle: Xml.Element => Boolean,
    titleLast: Boolean = false
  ): (Option[Xml.Element], Xml.Nodes) =
    val matches: Seq[Xml.Element] = children.flatMap(_.asElement).filter(isTitle)
    val title: Option[Xml.Element] = if titleLast then matches.lastOption else matches.headOption
    val body: Xml.Nodes =
      children.filterNot(node => title.exists(element => node.asElement.contains(element)))
    (title, body)
