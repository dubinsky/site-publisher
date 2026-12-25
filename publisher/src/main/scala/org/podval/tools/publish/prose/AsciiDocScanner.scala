package org.podval.tools.publish.prose

import ProseLayout.Token
import scala.annotation.tailrec

/** Mark AsciiDoc inline atoms. There is no inline source tree to walk. */
object AsciiDocScanner:
  def tokens(text: String): List[Token] = parse(text, "", Nil)

  // `done` is reversed: a long paragraph has thousands of tokens, too many for a frame per token.
  @tailrec
  private def parse(rest: String, word: String, done: List[Token]): List[Token] =
    if rest.isEmpty then finish(word, done).reverse
    else atom(rest) match
      case Some(consumed, produced) =>
        parse(rest.substring(consumed), "", produced.reverse ++ finish(word, done))
      case None if isSpace(rest.charAt(0)) =>
        val (run, tail) = rest.span(isSpace)
        parse(tail, "", Token.Spaces(run) :: finish(word, done))
      case None =>
        val size: Int = Character.charCount(rest.codePointAt(0))
        parse(rest.substring(size), word + rest.substring(0, size), done)

  private def finish(word: String, done: List[Token]): List[Token] =
    if word.isEmpty then done else Token.Word(word) :: done

  private def isSpace(ch: Char): Boolean = ch == ' ' || ch == '\t'

  /** Consumed length and the tokens that replace that slice. */
  private def atom(rest: String): Option[(Int, List[Token])] =
    literalAtom(rest)
      .orElse(formatting(rest))
      .orElse(linkAtom(rest))

  /** Opener is not an emphasis mark: escape, passthrough, code, footnote. */
  private def literalAtom(rest: String): Option[(Int, List[Token])] =
    escaped(rest).orElse(passthrough(rest)).orElse(monospace(rest)).orElse(footnote(rest))

  private def linkAtom(rest: String): Option[(Int, List[Token])] =
    macroOrAnchor(rest).orElse(urlOrAttribute(rest))

  private def escaped(rest: String): Option[(Int, List[Token])] =
    if rest.startsWith("\\") && rest.length > 1 then
      val size: Int = 1 + Character.charCount(rest.codePointAt(1))
      Some((size, List(Token.Atom(rest.substring(0, size)))))
    else None

  private val passMacroOpen = """^pass(?::[a-zA-Z,]+)?\[""".r

  private def passthrough(rest: String): Option[(Int, List[Token])] =
    passMacroOpen.findPrefixMatchOf(rest) match
      case Some(opened) => bracketAtom(rest, opened.end)
      case None =>
        delimited(rest, "+++").orElse(delimited(rest, "$$")).orElse(delimited(rest, "++")).orElse(constrainedPlus(rest))

  private def delimited(rest: String, delim: String): Option[(Int, List[Token])] =
    if rest.startsWith(delim) then
      val close: Int = rest.indexOf(delim, delim.length)
      if close < 0 then None
      else
        val end: Int = close + delim.length
        Some((end, List(Token.Atom(rest.substring(0, end)))))
    else None

  private def constrainedPlus(rest: String): Option[(Int, List[Token])] =
    if rest.startsWith("+") && !rest.startsWith("++") && rest.length > 1 && !isSpace(rest.charAt(1)) then
      val close: Int = rest.indexOf('+', 1)
      if close > 1 && !isSpace(rest.charAt(close - 1)) then
        Some((close + 1, List(Token.Atom(rest.substring(0, close + 1)))))
      else None
    else None

  private def monospace(rest: String): Option[(Int, List[Token])] =
    delimited(rest, "``").orElse(delimited(rest, "`"))

  private val footnoteOpen = """^(footnoteref|footnote)(:[^\s\[]*)?\[""".r

  private def footnote(rest: String): Option[(Int, List[Token])] =
    footnoteOpen.findPrefixMatchOf(rest).flatMap: matched =>
      takeBracket(rest.substring(matched.end)).map: (body, consumedAfter) =>
        val marker: String = rest.substring(0, matched.end)
        val inner: String = if body.endsWith("]") then body.dropRight(1) else body
        val bodyTokens: List[Token] = ProseLayout.withGlue(AsciiDocScanner.tokens(inner), marker, "]")
        (matched.end + consumedAfter, bodyTokens)

  private val macroOpen = """^(\w+)(:{1,2})([^\s\[]*)\[""".r

  private def macroOrAnchor(rest: String): Option[(Int, List[Token])] =
    macroOpen.findPrefixMatchOf(rest) match
      case Some(opened) => bracketAtom(rest, opened.end)
      case None =>
        if rest.startsWith("[[[") then closeAtom(rest, "]]]")
        else if rest.startsWith("[[") then closeAtom(rest, "]]")
        else if rest.startsWith("<<") then closeAtom(rest, ">>")
        else None

  private def bracketAtom(rest: String, openEnd: Int): Option[(Int, List[Token])] =
    takeBracket(rest.substring(openEnd)).map: (_, consumed) =>
      val end: Int = openEnd + consumed
      (end, List(Token.Atom(rest.substring(0, end))))

  private def closeAtom(rest: String, close: String): Option[(Int, List[Token])] =
    val at: Int = rest.indexOf(close, close.length)
    if at < 0 then None
    else
      val end: Int = at + close.length
      Some((end, List(Token.Atom(rest.substring(0, end)))))

  private val bareUrl = """^(?:https?|file|ftp|irc)://\S+""".r
  private val email = """^[A-Za-z0-9._%+\-]+@[A-Za-z0-9.\-]+\.[A-Za-z]{2,}""".r
  private val attributeReference = """^\{[^\s}]+\}""".r

  private def urlOrAttribute(rest: String): Option[(Int, List[Token])] =
    val link = List(bareUrl, email).flatMap(_.findPrefixMatchOf(rest)).headOption
    link.map: matched =>
      val text: String = matched.matched
      val last: Char = text.charAt(text.length - 1)
      if text.length > 1 && (last == '.' || last == '?' || last == '!') then
        (text.length, List(Token.Atom(text.dropRight(1)), Token.Word(last.toString)))
      else (text.length, List(Token.Atom(text)))
    .orElse:
      attributeReference.findPrefixMatchOf(rest).map: matched =>
        (matched.end, List(Token.Atom(matched.matched)))

  private val marks: List[String] = List("**", "__", "~~", "^^", "*", "_", "~", "^", "\"`", "'`")

  private def formatting(rest: String): Option[(Int, List[Token])] =
    closedHash(rest).map: (_, end) =>
      // A # span stays one atom so a space inside it is not a wrap point.
      (end, List(Token.Atom(rest.substring(0, end))))
    .orElse:
      marks.find(rest.startsWith).flatMap: mark =>
        closeOf(rest, mark).map: close =>
          val end: Int = close + mark.length
          (end, ProseLayout.withGlue(tokens(rest.substring(mark.length, close)), mark, mark))

  /** Closer after atoms. A mark inside a link, code span, or other atom is not it. */
  private def closeOf(rest: String, mark: String): Option[Int] =
    def rec(pending: String, offset: Int, prevSpace: Boolean): Option[Int] =
      if pending.isEmpty then None
      else if pending.startsWith(mark) then
        // After a space this mark opens the next span, so it is not the closer.
        if prevSpace then rec(pending.substring(mark.length), offset + mark.length, false)
        else Some(offset)
      else literalAtom(pending).orElse(linkAtom(pending)).map(_._1) match
        case Some(taken) =>
          rec(pending.substring(taken), offset + taken, false)
        case None =>
          val size: Int = Character.charCount(pending.codePointAt(0))
          rec(pending.substring(size), offset + size, isSpace(pending.charAt(0)))
    if rest.length <= mark.length then None
    else rec(rest.substring(mark.length), mark.length, false)

  /** Closer still open at the end. `\#` is literal. `##` wins over `#`. */
  def hashOpen(text: String): Option[String] =
    def rec(rest: String, open: Option[String]): Option[String] =
      if rest.isEmpty then open
      else if rest.startsWith("\\") && rest.length > 1 then
        val size: Int = 1 + Character.charCount(rest.codePointAt(1))
        rec(rest.substring(size), open)
      else open match
        case None if rest.startsWith("##") => rec(rest.substring(2), Some("##"))
        case None if rest.startsWith("#") => rec(rest.substring(1), Some("#"))
        case Some(mark) if rest.startsWith(mark) => rec(rest.substring(mark.length), None)
        case _ =>
          val size: Int = Character.charCount(rest.codePointAt(0))
          rec(rest.substring(size), open)
    rec(text, None)

  /** A closed `#` or `##` span starting here. Unclosed stays none, so the marks remain words. */
  def closedHash(rest: String): Option[(String, Int)] =
    val mark: Option[String] =
      if rest.startsWith("##") then Some("##")
      else if rest.startsWith("#") then Some("#")
      else None
    mark.flatMap: opener =>
      def rec(pending: String, offset: Int): Option[Int] =
        if pending.isEmpty then None
        else if pending.startsWith("\\") && pending.length > 1 then
          val size: Int = 1 + Character.charCount(pending.codePointAt(1))
          rec(pending.substring(size), offset + size)
        else if pending.startsWith(opener) then Some(offset + opener.length)
        else
          val size: Int = Character.charCount(pending.codePointAt(0))
          rec(pending.substring(size), offset + size)
      rec(rest.substring(opener.length), opener.length).map(end => (opener, end))

  /** Body including the closing `]`, and how many characters of `rest` that is. `\]` stays literal. */
  private def takeBracket(rest: String): Option[(String, Int)] =
    @tailrec
    def rec(pending: String, consumed: Int): Option[(String, Int)] =
      if pending.isEmpty then None
      else if pending.startsWith("\\]") then rec(pending.substring(2), consumed + 2)
      else if pending.startsWith("]") then Some((rest.substring(0, consumed + 1), consumed + 1))
      else
        val size: Int = Character.charCount(pending.codePointAt(0))
        rec(pending.substring(size), consumed + size)
    rec(rest, 0)
