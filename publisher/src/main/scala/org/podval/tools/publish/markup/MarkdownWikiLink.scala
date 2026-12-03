package org.podval.tools.publish.markup

import org.podval.xml.Xml
import scala.annotation.tailrec

object MarkdownWikiLink:
  @tailrec
  def convert(result: Xml.Nodes, text: String): Xml.Nodes =
    if text.isEmpty then result else
      val startTransclusion: Int = text.indexOf(WikiLink.startTransclusion)
      val startLink: Int = text.indexOf(WikiLink.startLink)
      val start: Int =
        if startTransclusion == -1 || startTransclusion > startLink then startLink
        else startTransclusion
      val end: Int = if start == -1 then -1 else text.indexOf(WikiLink.end, start)
      if end == -1 then result ++ Seq(Xml.text(text)) else
        val before: String = text.substring(0, start)
        val matched: String = text.substring(start, end + WikiLink.end.length)
        val after: String = text.substring(end + WikiLink.end.length)
        val link: Xml.Node = WikiLink.parseTarget(matched) match
          case Some(target) => WikiLink.make(target.transclude, target.ref, target.label)
          case None => Xml.text(matched)
        convert(
          result ++ Option.when(before.nonEmpty)(Xml.text(before)).toSeq ++ Seq(link),
          after
        )
