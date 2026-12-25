package org.podval.tools.publish.markup

import org.podval.xml.Xml

object PlainText:
  private val diplomaticSkip: Set[String] = Set(
    "note", "corr", "reg", "expan", "ex", "supplied", "rdg", "figDesc", "figure", "graphic", "fw"
  )

  private val diplomaticBlocks: Set[String] = Set(
    "p", "ab", "l", "lg", "head", "item", "cell", "row", "div", "quote", "table", "sp", "speaker"
  )

  /** Diplomatic `text/body` only. Not the tree after `TeiMarkup.process`. */
  def diplomaticBody(root: Xml.Element): String =
    val body: Option[Xml.Element] =
      root.childNamed("text").flatMap(_.childNamed("body"))
    val raw: String = body.fold("")(element => new Diplomatic(element).result())
    raw.replaceAll("\\s+", " ").trim

  // U+002D only. A maqaf (U+05BE) is not a line-break hyphen.
  private val breakHyphen: Char = '-'

  private def isLetterOrNumber(c: Char): Boolean =
    if c.isLetter then true
    else
      val kind: Int = Character.getType(c)
      kind == Character.DECIMAL_DIGIT_NUMBER ||
        kind == Character.LETTER_NUMBER ||
        kind == Character.OTHER_NUMBER ||
        kind == Character.NON_SPACING_MARK ||
        kind == Character.COMBINING_SPACING_MARK ||
        kind == Character.ENCLOSING_MARK

  // Joined spelling for a break="no" hyphen. The diplomatic characters stay.
  private final class Diplomatic(root: Xml.Element):
    private enum Phase:
      case Idle
      case Accumulating(joined: StringBuilder)
      case HoldingHyphen(joined: StringBuilder, held: StringBuilder)
      case Closed(joined: StringBuilder)
      case ClosedHyphen(joined: StringBuilder, held: StringBuilder)
      case SkipWs(joined: StringBuilder)

    private val buf: StringBuilder = new StringBuilder
    // Tokens already closed by punctuation or an authored hyphen, emitted when the word ends.
    private var parked: List[String] = Nil
    private var phase: Phase = Phase.Idle

    def result(): String =
      root.getChildren.foreach(appendNode)
      endWord()
      buf.result()

    private def appendNode(node: Xml.Node): Unit =
      node.asElement match
        case Some(child) => appendElement(child)
        case None => appendAtom(node.asAtom.getOrElse(""))

    private def appendElement(element: Xml.Element): Unit =
      val name: String = element.getName.localName
      if diplomaticSkip.contains(name) then ()
      else if name == "lb" && isBreakNo(element) then onBreakNo()
      else if name == "lb" || name == "pb" then
        endWord()
        space()
      else if diplomaticBlocks.contains(name) then
        endWord()
        space()
        element.getChildren.foreach(appendNode)
      else
        // An inline element is not a word break, so a hyphen still sees an lb inside it.
        element.getChildren.foreach(appendNode)

    private def isBreakNo(element: Xml.Element): Boolean =
      element.get("break").exists(_.trim == "no")

    private def onBreakNo(): Unit = phase match
      // Still accumulating: consecutive break="no" hyphens are one token.
      case Phase.HoldingHyphen(joined, held) =>
        buf.append(held)
        phase = Phase.SkipWs(joined)
      // Closed by punctuation or an authored hyphen: a later break hyphen is its own token.
      case Phase.ClosedHyphen(joined, held) if breakHyphenAtEnd =>
        buf.append(held)
        skipAfterClosedBreak(joined)
      case Phase.Closed(joined) if breakHyphenAtEnd =>
        skipAfterClosedBreak(joined)
      case Phase.Idle if breakHyphenAtEnd =>
        skipAfterClosedBreak(new StringBuilder)
      case _ => ()

    private def skipAfterClosedBreak(joined: StringBuilder): Unit =
      parkJoined(joined)
      joined.append(runBeforeBreakHyphen)
      phase = Phase.SkipWs(joined)

    // Reads the buffer from its end: the text before it can be a whole document.
    private def beforeTrailingWhitespace: Iterator[Char] =
      buf.reverseIterator.dropWhile(_.isWhitespace)

    private def breakHyphenAtEnd: Boolean =
      beforeTrailingWhitespace.nextOption().contains(breakHyphen)

    private def runBeforeBreakHyphen: String =
      beforeTrailingWhitespace.drop(1).takeWhile(isLetterOrNumber).toList.reverse.mkString

    private def parkJoined(joined: StringBuilder): Unit =
      if joined.nonEmpty then parked = parked :+ joined.toString
      joined.clear()

    private def endWord(): Unit =
      val ws: String = phase match
        case Phase.HoldingHyphen(_, held) => held.toString
        case Phase.ClosedHyphen(_, held) => held.toString
        case _ => ""
      flushJoined()
      if ws.nonEmpty then buf.append(ws)

    private def flushJoined(): Unit =
      phase match
        case Phase.Idle => ()
        case Phase.Accumulating(joined) => parkJoined(joined)
        case Phase.HoldingHyphen(joined, _) => parkJoined(joined)
        case Phase.Closed(joined) => parkJoined(joined)
        case Phase.ClosedHyphen(joined, _) => parkJoined(joined)
        case Phase.SkipWs(joined) => parkJoined(joined)
      phase = Phase.Idle
      val tokens: List[String] = parked
      parked = Nil
      tokens.foreach: token =>
        space()
        buf.append(token)

    private def space(): Unit =
      if buf.nonEmpty && !buf.last.isWhitespace then buf.append(' ')

    private def appendAtom(text: String): Unit =
      if text.isEmpty then ()
      else phase match
        case Phase.Idle => buf.append(text)
        case _ => appendJoining(text)

    private def appendJoining(text: String): Unit =
      if text.isEmpty then ()
      else phase match
        case Phase.Idle =>
          buf.append(text)
        case Phase.SkipWs(joined) =>
          val (ws, rest) = text.span(_.isWhitespace)
          buf.append(ws)
          if rest.nonEmpty then
            phase = Phase.Accumulating(joined)
            appendJoining(rest)
        case Phase.HoldingHyphen(joined, held) =>
          appendHyphenPending(joined, held, text)
        case Phase.ClosedHyphen(joined, held) =>
          appendHyphenPending(joined, held, text)
        case Phase.Closed(joined) =>
          val (ws, afterWs) = text.span(_.isWhitespace)
          if ws.nonEmpty then
            flushJoined()
            buf.append(ws)
            appendJoining(afterWs)
          else if text.head == breakHyphen then
            buf.append(breakHyphen)
            phase = Phase.ClosedHyphen(joined, new StringBuilder)
            appendJoining(text.drop(1))
          else
            val (chunk, after) = text.span(c => c != breakHyphen && !c.isWhitespace)
            buf.append(chunk)
            appendJoining(after)
        case Phase.Accumulating(joined) =>
          val (run, rest) = text.span(isLetterOrNumber)
          if run.nonEmpty then
            buf.append(run)
            joined.append(run)
            appendJoining(rest)
          else
            val (ws, afterWs) = text.span(_.isWhitespace)
            if ws.nonEmpty then
              flushJoined()
              buf.append(ws)
              appendJoining(afterWs)
            else if text.head == breakHyphen then
              buf.append(breakHyphen)
              phase = Phase.HoldingHyphen(joined, new StringBuilder)
              appendJoining(text.drop(1))
            else
              val (punct, after) = text.span: c =>
                !c.isWhitespace && c != breakHyphen && !isLetterOrNumber(c)
              buf.append(punct)
              phase = Phase.Closed(joined)
              appendJoining(after)

    private def appendHyphenPending(joined: StringBuilder, held: StringBuilder, text: String): Unit =
      val (ws, rest) = text.span(_.isWhitespace)
      if rest.isEmpty then held.append(ws)
      else if ws.nonEmpty || held.nonEmpty then
        val boundary: String = held.toString + ws
        flushJoined()
        buf.append(boundary)
        appendJoining(rest)
      else
        phase = Phase.Closed(joined)
        appendJoining(text)

  def visible(element: Xml.Element, skipNotes: Boolean, skipTips: Boolean): String =
    val buf: StringBuilder = element.getChildren.foldLeft(new StringBuilder): (acc, node) =>
      append(acc, node, skipNotes, skipTips)
    buf.result().replaceAll("\\s+", " ").trim

  private def append(
    buf: StringBuilder,
    node: Xml.Node,
    skipNotes: Boolean,
    skipTips: Boolean
  ): StringBuilder =
    node.asElement match
      case Some(child) if skipNotes && child.isNamed("note") => buf
      case Some(child) if skipTips && isTip(child) => buf
      case Some(child) =>
        child.getChildren.foldLeft(buf): (acc, nested) =>
          append(acc, nested, skipNotes, skipTips)
      case None => buf.append(node.asAtom.getOrElse(""))

  def isTip(element: Xml.Element): Boolean =
    val tokens: Seq[String] = element.getClasses ++
      element.get("tei-class").toSeq.flatMap(_.split(' ')).map(_.trim).filter(_.nonEmpty)
    tokens.exists(_.endsWith("-tip"))
