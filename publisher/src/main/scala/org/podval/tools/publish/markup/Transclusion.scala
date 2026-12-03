package org.podval.tools.publish.markup

import org.podval.tools.publish.util.{Files, Strings}
import org.podval.xml.{CssClass, Xml}

object Transclusion:
  object ChromeClass extends CssClass("transclusion")
  object HeaderClass extends CssClass("transclusion-header")
  object SourceClass extends CssClass("transclusion-source")
  object ContentClass extends CssClass("transclusion-content")
  object UnresolvedClass extends CssClass("unresolved-transclusion")
  object LoopClass extends CssClass("transclusion-loop")

  def isChrome(element: Xml.Element): Boolean = element.has(ChromeClass)

  // Obsidian Bases files are queries (`![[Books.base]]`, `![[Books.base#Favorites]]`).
  // The category member list replaces them. Drop the embed and do not report it.
  private[publish] def isObsidianBase(href: String): Boolean =
    val (path: String, _) = Strings.splitFirst(href.trim, '#')
    val name: String = path.split('/').map(_.trim).filterNot(_.isEmpty).lastOption.getOrElse(path.trim)
    Files.nameAndExtension(name)._2.exists(_.equalsIgnoreCase("base"))
