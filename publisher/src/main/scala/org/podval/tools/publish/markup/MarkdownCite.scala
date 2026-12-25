package org.podval.tools.publish.markup

import org.podval.xml.{Xml, XmlElement}
import scala.annotation.tailrec
import scala.collection.mutable.ListBuffer

object MarkdownCite:
  /** FlexMark turns `\@` into `@`. Keep the escaped `@` out of citation scanning. */
  private[markup] val escapedAt: String = "\uE000"

  def protectEscapedAt(source: String): String =
    val result: StringBuilder = new StringBuilder(source.length)
    var i: Int = 0
    var fence: String = ""
    while i < source.length do
      val lineStart: Boolean = i == 0 || source.charAt(i - 1) == '\n'
      if fence.isEmpty && lineStart && (source.startsWith("```", i) || source.startsWith("~~~", i)) then
        fence = if source.startsWith("```", i) then "```" else "~~~"
        result.append(source.charAt(i))
        i += 1
      else if fence.nonEmpty && lineStart && source.startsWith(fence, i) then
        fence = ""
        result.append(source.charAt(i))
        i += 1
      else if fence.nonEmpty then
        result.append(source.charAt(i))
        i += 1
      else if source.charAt(i) == '`' then
        val ticks: Int = tickRun(source, i)
        val close: Int = closingTicks(source, i + ticks, ticks)
        if close < 0 then
          result.append(source.charAt(i))
          i += 1
        else
          result.append(source.substring(i, close + ticks))
          i = close + ticks
      else if source.charAt(i) == '\\' && i + 1 < source.length && source.charAt(i + 1) == '@' && !escapedSlash(source, i) then
        result.append(escapedAt)
        i += 2
      else
        result.append(source.charAt(i))
        i += 1
    result.toString

  private def tickRun(source: String, from: Int): Int =
    source.substring(from).takeWhile(_ == '`').length

  private def closingTicks(source: String, from: Int, ticks: Int): Int =
    var i: Int = from
    var found: Int = -1
    while i < source.length && found < 0 do
      if source.charAt(i) == '`' && tickRun(source, i) == ticks then found = i
      else i += 1
    found

  private def escapedSlash(source: String, at: Int): Boolean =
    var n: Int = 0
    var i: Int = at - 1
    while i >= 0 && source.charAt(i) == '\\' do
      n += 1
      i -= 1
    n % 2 == 1

  def convertElement(element: Xml.Element): Xml.Element =
    // Lookup stops at code, so a cite created here would drop the text and the warning.
    if isVerbatim(element) then element
    else
      val converted: Xml.Element =
        if isBibliographyFence(element)
        then Citation.listPlaceholder
        else element.convertText(convert(Seq.empty, _))
      converted.setChildren(converted.getChildren.map(child =>
        child.asElement.fold(child)(convertElement)
      ))

  private def isVerbatim(element: Xml.Element): Boolean =
    element.isElement(XmlElement.Code) || element.isElement(XmlElement.Pre)

  private def isBibliographyFence(element: Xml.Element): Boolean =
    element.isElement(XmlElement.P) && element.getText.trim == ":::bibliography"

  private[markup] def convert(result: Xml.Nodes, text: String): Xml.Nodes =
    val acc: ListBuffer[Xml.Node] = ListBuffer.from(result)
    convertInto(acc, text)
    acc.toSeq

  @tailrec
  private def convertInto(result: ListBuffer[Xml.Node], text: String): Unit =
    if text.isEmpty then ()
    else
      val bracket: Int = text.indexOf("[@")
      val bracketSuppress: Int = text.indexOf("[-@")
      val nextBracket: Int =
        if bracket == -1 then bracketSuppress
        else if bracketSuppress == -1 then bracket
        else Math.min(bracket, bracketSuppress)
      val narrative: Int = findNarrative(text)
      val (start: Int, kind: Kind) =
        if nextBracket == -1 && narrative == -1 then (-1, Kind.Parenthetical)
        else if nextBracket == -1 then (narrative, Kind.Narrative)
        else if narrative == -1 || nextBracket <= narrative then
          (nextBracket, if text.startsWith("[-@", nextBracket) then Kind.Suppress else Kind.Parenthetical)
        else (narrative, Kind.Narrative)
      if start == -1 then result += Xml.text(restoreEscapedAt(text))
      else
        val before: String = restoreEscapedAt(text.substring(0, start))
        val (cite, after) = kind match
          case Kind.Narrative =>
            val keyEnd: Int = keyEndIndex(text, start + 1)
            val key: String = text.substring(start + 1, keyEnd)
            (Citation.cite(Citation.Mode.Narrative, Seq(Citation.Item(key))), text.substring(keyEnd))
          case Kind.Parenthetical | Kind.Suppress =>
            val close: Int = text.indexOf(']', start)
            if close == -1 then (Xml.text(restoreEscapedAt(text.substring(start))), "")
            else
              val inner: String = text.substring(start + 1, close)
              val mode: Citation.Mode =
                if kind == Kind.Suppress || inner.startsWith("-@") then Citation.Mode.SuppressAuthor
                else Citation.Mode.Parenthetical
              val items: Seq[Citation.Item] = parseBracket(inner)
              (Citation.cite(mode, items), text.substring(close + 1))
        if before.nonEmpty then result += Xml.text(before)
        result += cite
        convertInto(result, after)

  private def restoreEscapedAt(text: String): String =
    text.replace(escapedAt, "@")

  private enum Kind derives CanEqual:
    case Parenthetical, Narrative, Suppress

  private def findNarrative(text: String): Int =
    var i: Int = 0
    while i < text.length do
      if text.charAt(i) == '@' && (i == 0 || text.charAt(i - 1).isWhitespace || "([{\"'".contains(text.charAt(i - 1))) then
        val keyStart: Int = i + 1
        if keyStart < text.length && text.charAt(keyStart).isLetter then
          val keyEnd: Int = keyEndIndex(text, keyStart)
          val key: String = text.substring(keyStart, keyEnd)
          if Citation.isBibKey(key) && !looksLikeEmail(text, i, keyEnd) then return i
      i += 1
    -1

  private def keyEndIndex(text: String, from: Int): Int =
    @tailrec
    def grow(acc: String, rest: String): Int =
      if rest.isEmpty then from + acc.length
      else
        val next: String = acc + rest.substring(0, 1)
        // Narrative `@key` stops at `.`, `/`, and `+` so `@foo.bar` and a sentence period stay text.
        // Bracket and AsciiDoc cites still accept those characters through `Citation.isBibKey`.
        if next.forall(c => c.isLetterOrDigit || c == '_' || c == '-' || c == ':') then grow(next, rest.substring(1))
        else from + acc.length
    grow("", text.substring(from))

  private def looksLikeEmail(text: String, at: Int, keyEnd: Int): Boolean =
    at > 0 && text.charAt(at - 1).isLetterOrDigit && keyEnd < text.length && text.charAt(keyEnd) == '.'

  private def parseBracket(inner: String): Seq[Citation.Item] =
    val body: String = inner.stripPrefix("-").trim
    body.split(';').toSeq.map(_.trim).filter(_.nonEmpty).flatMap: piece =>
      Citation.parseKeyLocator(piece.stripPrefix("@").trim)
