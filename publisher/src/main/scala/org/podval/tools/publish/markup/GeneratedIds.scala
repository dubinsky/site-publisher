package org.podval.tools.publish.markup

import org.podval.tools.publish.util.IdGenerator
import org.podval.xml.Xml

/** Suffix colliding generated heading and glossary ids. */
object GeneratedIds:
  def uniquify(xml: Xml.Element, report: PageErrorReporter): Xml.Element =
    val used: scala.collection.mutable.Set[String] = scala.collection.mutable.Set.empty
    def loop(element: Xml.Element): Xml.Element =
      val withChildren: Xml.Element = element.setChildren(element.getChildren.map: node =>
        node.asElement.fold(node)(loop)
      )
      withChildren.getId.filter(_.nonEmpty) match
        case None => withChildren
        case Some(id) =>
          if !used.contains(id) then
            used += id
            withChildren
          else if generatedSection(withChildren) || generatedGlossary(withChildren) then
            val next: String = IdGenerator.unused(id, used.toSet)
            report.error(PageErrorKind.Duplicate, s"Duplicate id '$id'; using '$next'")
            used += next
            retarget(withChildren, id, next)
          else if WikiBlock.is(withChildren) then
            withChildren
          else
            report.error(PageErrorKind.Duplicate, s"Duplicate id '$id'")
            withChildren
    loop(xml)

  private def generatedSection(element: Xml.Element): Boolean =
    Section.is(element) && Section.heading(element).exists: header =>
      val slug: String = IdGenerator.toId(Section.headingText(header))
      element.getId.contains(slug) || element.getId.exists(_.startsWith("_generated_id"))

  private def generatedGlossary(element: Xml.Element): Boolean =
    Glossary.isItem(element) && element.getId.exists: id =>
      val term: String = element.childElements.find(_.isNamed("dt")).map(_.getText).getOrElse(element.getText)
      id == IdGenerator.toId(term)

  private def retarget(element: Xml.Element, oldId: String, newId: String): Xml.Element =
    val renamed: Xml.Element = element.setId(newId)
    if !Section.is(renamed) then renamed
    else renamed.transform: child =>
      if Section.isPermalink(child) && child.getHref.contains(s"#$oldId") then child.setHref(s"#$newId")
      else child
