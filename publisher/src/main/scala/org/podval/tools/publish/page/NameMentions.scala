package org.podval.tools.publish.page

import org.podval.tools.publish.markup.{DocumentHeader, EntityKind, Pb, PlainText}
import org.podval.xml.Xml
import scala.collection.mutable

/** `@ref` is the raw string. The page graph is not complete while the tree is converted. */
final case class NameMention(ref: String, n: Option[String], form: String, kind: EntityKind) derives CanEqual

object NameMentions:
  private[publish] def harvest(xml: Xml.Element): Seq[NameMention] =
    val found: mutable.ListBuffer[NameMention] = mutable.ListBuffer.empty
    def walk(element: Xml.Element, n: Option[String], ancestors: List[Xml.Element]): Option[String] =
      // A `pb` without `@n` does not open a page. `missing` and `empty` still do when `@n` is set.
      val opened: Option[String] =
        if element.isNamed("pb") then Pb.from(element).flatMap(_.n).orElse(n)
        else n
      EntityKind.forNameElement(element.getName.localName).foreach: kind =>
        val skipped: Boolean = ancestors.exists: el =>
          el.isNamed("editor") && (
            DocumentHeader.editorRole(el, "transcriber") ||
            DocumentHeader.editorRole(el, "translator")
          )
        if !skipped then
          val form: String = PlainText.visible(element, skipNotes = true, skipTips = true)
          element.get("ref").map(_.trim).filter(_.nonEmpty).filter(_ => form.nonEmpty).foreach: ref =>
            found += NameMention(ref, n, form, kind)
      element.childElements.foldLeft(opened): (current, child) =>
        walk(child, current, element :: ancestors)
    val _ = walk(xml, None, Nil)
    found.toSeq
