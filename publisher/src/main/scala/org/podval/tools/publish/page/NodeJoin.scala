package org.podval.tools.publish.page

import org.podval.xml.Xml

/** Join node groups with one separator. Empty input stays empty; one group is unchanged. */
private[page] object NodeJoin:
  def groups(parts: Seq[Xml.Nodes], separator: Xml.Node): Xml.Nodes =
    parts match
      case Seq() => Seq.empty
      case Seq(one) => one
      case many => many.reduce((left, right) => left ++ Seq(separator) ++ right)

  def nodes(items: Seq[Xml.Node], separator: Xml.Node): Xml.Nodes =
    groups(items.map(item => Seq(item)), separator)
