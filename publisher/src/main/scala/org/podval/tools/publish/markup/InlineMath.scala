package org.podval.tools.publish.markup

import org.podval.xml.Xml

/** Rewrites Pandoc-style inline `$…$` math in text nodes to `\(…\)`.
  * Display `$$…$$` spans and raw/code elements are left untouched.
  */
object InlineMath:
  private val skipElements: Set[String] = Set("code", "pre", "script", "style", "textarea")

  def convert(element: Xml.Element): Xml.Element =
    if skipElements.contains(element.getName.localName.toLowerCase) then element
    else
      val children: Xml.Nodes = element.getChildren
      var changed: Boolean = false
      val rewritten: Seq[Xml.Node] = children.map: node =>
        node.asText match
          case Some(text) =>
            val next: String = convertText(text)
            if next eq text then node
            else
              changed = true
              Xml.text(next)
          case None =>
            node.asElement match
              case Some(child) =>
                val next: Xml.Element = convert(child)
                if next eq child then node
                else
                  changed = true
                  next
              case None => node
      if changed then element.setChildren(rewritten) else element

  def convertText(text: String): String =
    val firstDollar: Int = text.indexOf('$')
    if firstDollar == -1 then return text

    val len: Int = text.length
    val out: java.lang.StringBuilder = new java.lang.StringBuilder(len)
    var i: Int = 0
    var changed: Boolean = false

    while i < len do
      val c: Char = text.charAt(i)
      if c != '$' || isEscaped(text, i) then
        out.append(c)
        i += 1
      else if i + 1 < len && text.charAt(i + 1) == '$' then
        val close: Int = findClosingDoubleDollar(text, i + 2)
        if close == -1 then
          out.append("$$")
          i += 2
        else
          out.append(text, i, close + 2)
          i = close + 2
      else if isOpeningSingleDollar(text, i) then
        val close: Int = findClosingSingleDollar(text, i + 1)
        if close == -1 then
          out.append('$')
          i += 1
        else
          out.append("""\(""")
          out.append(text, i + 1, close)
          out.append("""\)""")
          changed = true
          i = close + 1
      else
        out.append('$')
        i += 1

    if changed then out.toString else text

  private def isEscaped(text: String, index: Int): Boolean =
    var backslashes: Int = 0
    var j: Int = index - 1
    while j >= 0 && text.charAt(j) == '\\' do
      backslashes += 1
      j -= 1
    (backslashes % 2) == 1

  private def isOpeningSingleDollar(text: String, index: Int): Boolean =
    index + 1 < text.length && !text.charAt(index + 1).isWhitespace

  private def isClosingSingleDollar(text: String, index: Int): Boolean =
    !text.charAt(index - 1).isWhitespace &&
      (index + 1 >= text.length || !isAsciiDigit(text.charAt(index + 1)))

  private def isAsciiDigit(c: Char): Boolean = c >= '0' && c <= '9'

  private def findClosingDoubleDollar(text: String, from: Int): Int =
    val len: Int = text.length
    var i: Int = from
    while i + 1 < len do
      if text.charAt(i) == '$' && text.charAt(i + 1) == '$' && !isEscaped(text, i) then
        return i
      i += 1
    -1

  private def findClosingSingleDollar(text: String, from: Int): Int =
    val len: Int = text.length
    var i: Int = from
    while i < len do
      if text.charAt(i) == '$' && !isEscaped(text, i) then
        if i + 1 < len && text.charAt(i + 1) == '$' then
          i += 2
        else if isClosingSingleDollar(text, i) then
          return i
        else
          i += 1
      else
        i += 1
    -1
