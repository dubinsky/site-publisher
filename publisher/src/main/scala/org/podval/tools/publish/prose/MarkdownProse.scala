package org.podval.tools.publish.prose

import com.vladsch.flexmark.ast.*
import com.vladsch.flexmark.ext.autolink.AutolinkExtension
import com.vladsch.flexmark.ext.definition.{DefinitionExtension, DefinitionItem, DefinitionList, DefinitionTerm}
import com.vladsch.flexmark.ext.footnotes.{Footnote, FootnoteBlock, FootnoteExtension}
import com.vladsch.flexmark.ext.gfm.strikethrough.{Strikethrough, StrikethroughExtension}
import com.vladsch.flexmark.ext.gfm.tasklist.{TaskListExtension, TaskListItem}
import com.vladsch.flexmark.ext.tables.{TableBlock, TablesExtension}
import com.vladsch.flexmark.ext.wikilink.{WikiImage, WikiLink, WikiLinkExtension}
import com.vladsch.flexmark.html.HtmlRenderer
import com.vladsch.flexmark.parser.Parser
import com.vladsch.flexmark.util.ast.{Block, Document, Node}
import com.vladsch.flexmark.util.data.MutableDataSet
import scala.annotation.tailrec
import scala.jdk.CollectionConverters.SeqHasAsJava

import ProseLayout.Token

/** Reflow Markdown by splicing Flexmark offsets back into the original text. */
object MarkdownProse extends ProseFormatter:
  override def count: PrettyPrint.Counts = PrettyPrint.Counts(markdown = 1)

  override def format(source: String, options: ProseOptions): Either[ProseFailure, String] =
    FrontMatterFence.withoutFence(source).flatMap: (prefix, body) =>
      val document: Node = parser.parse(body)
      val spans: List[(Int, Int)] = MarkdownComment.blockCommentSpans(body)
      val edits: List[ProseLayout.Edit] = walk(document, body, options).filterNot: edit =>
        spans.exists(span => edit.start < span._2 && span._1 < edit.end)
      ProseLayout.splice(body, edits) match
        case Left(detail) => Left(ProseFailure.Malformed(detail))
        case Right(text) => Right(prefix + text)

  /** Block class names in preorder, for the parse-stability test. */
  def blockPreorder(source: String): Either[ProseFailure, List[String]] =
    FrontMatterFence.withoutFence(source).map: (_, body) =>
      blocks(parser.parse(body))

  private def blocks(node: Node): List[String] =
    val here: List[String] = if node.isInstanceOf[Block] then List(node.getClass.getSimpleName) else Nil
    here ++ children(node).flatMap(blocks)

  private[publish] val extensionsCommon
    : List[Parser.ParserExtension & HtmlRenderer.HtmlRendererExtension] =
    List(
      DefinitionExtension.create,
      FootnoteExtension.create,
      MarkdownInlineFootnote,
      StrikethroughExtension.create,
      MarkdownHighlight,
      MarkdownComment,
      TablesExtension.create,
      TaskListExtension.create
    )

  private[publish] val parserExtensions: List[Parser.ParserExtension] =
    extensionsCommon :+ AutolinkExtension.create

  private lazy val parser: Parser =
    val data = new MutableDataSet()
    data.set(WikiLinkExtension.LINK_FIRST_SYNTAX, java.lang.Boolean.TRUE)
    data.set(WikiLinkExtension.ALLOW_ANCHORS, java.lang.Boolean.TRUE)
    data.set(WikiLinkExtension.IMAGE_LINKS, java.lang.Boolean.TRUE)
    Parser.builder(data).extensions((parserExtensions :+ WikiLinkExtension.create).asJava).build

  private def walk(node: Node, source: String, options: ProseOptions): List[ProseLayout.Edit] =
    node match
      case paragraph: Paragraph =>
        editParagraph(paragraph, source, options).toList
      case _: Heading | _: FencedCodeBlock | _: IndentedCodeBlock | _: ThematicBreak | _: HtmlBlock |
           _: HtmlCommentBlock | _: Reference | _: TableBlock | _: DefinitionTerm =>
        Nil
      case _ if descend(node) =>
        children(node).flatMap(walk(_, source, options))
      case _ =>
        Nil

  private def descend(node: Node): Boolean = node match
    case _: Document | _: BlockQuote | _: BulletList | _: OrderedList | _: ListItem | _: TaskListItem |
         _: DefinitionList | _: DefinitionItem | _: FootnoteBlock =>
      true
    case _ => false

  private def editParagraph(paragraph: Paragraph, source: String, options: ProseOptions): Option[ProseLayout.Edit] =
    val start: Int = paragraph.getStartOffset
    val end: Int = paragraph.getEndOffset
    val verbatim: String = source.substring(start, end)
    // A GFM table does not interrupt a paragraph, so its rows stay in this one.
    // Joining those lines would remove the row breaks.
    // A box-drawing border is the same kind of row.
    if hasTableSeparator(verbatim) || ProseLayout.hasBoxTable(verbatim) then None
    else continuation(paragraph, source) match
      case None => None
      case Some(contPrefix) =>
        val lineStart: Int = startOfLine(source, start)
        val already: Int = ProseLayout.columns(source.substring(lineStart, start))
        val tokens: List[Token] = paragraphTokens(paragraph, source)
        // The tasks bar shows only the first physical line, so a wrap or a sentence break hides the rest.
        val prose: ProseOptions =
          if ancestors(paragraph).exists(_.isInstanceOf[TaskListItem]) then
            options.copy(width = 0, sentencePerLine = false)
          else options
        val body: String = ProseLayout.layout(
          tokens, prose, already, contPrefix, (following, _) => MarkdownLeadIn.matches(following)
        )
        val text: String = if verbatim.endsWith("\n") then body + "\n" else body
        Some(ProseLayout.Edit(start, end, text))

  /** A delimiter row (`| --- | --- |`, `--- | ---`, `| :--- |`) anywhere in the paragraph. */
  private def hasTableSeparator(text: String): Boolean =
    linesOf(text).exists(tableSeparatorLine)

  private def linesOf(text: String): List[String] =
    if text.isEmpty then Nil
    else
      val (line, rest) = text.span(_ != '\n')
      line :: linesOf(rest.drop(1))

  private def tableSeparatorLine(line: String): Boolean =
    val body: String = line.dropWhile(ch => ch == ' ' || ch == '\t' || ch == '>').trim
    val cells: List[String] = splitCells(body)
    cells.exists(_.nonEmpty) && cells.forall(separatorCell)

  private def splitCells(text: String): List[String] =
    if !text.contains('|') then Nil
    else cellsFrom(text)

  private def cellsFrom(text: String): List[String] =
    val (cell, rest) = text.span(_ != '|')
    cell.trim :: (if rest.isEmpty then Nil else cellsFrom(rest.drop(1)))

  private def separatorCell(cell: String): Boolean =
    cell.isEmpty || cell.matches(":?-{3,}:?")

  private def continuation(paragraph: Node, source: String): Option[String] =
    val start: Int = paragraph.getStartOffset
    val observed: String = source.substring(startOfLine(source, start), start)
    val chain: List[Node] = ancestors(paragraph)
    val inQuote: Boolean = chain.exists(_.isInstanceOf[BlockQuote])
    val inList: Boolean = chain.exists(node =>
      node.isInstanceOf[ListItem] || node.isInstanceOf[FootnoteBlock] || node.isInstanceOf[DefinitionItem]
    )
    if inQuote && inList && quoteInList.matches(observed) then Some(observed)
    else if inQuote && inList && listInQuote.findPrefixMatchOf(observed).isDefined then
      val quote: String = quoteMarks.findPrefixOf(observed).getOrElse("")
      Some(quote + " " * (ProseLayout.columns(observed) - ProseLayout.columns(quote)))
    else if inQuote && quoteOnly.matches(observed) then Some(observed)
    else if inList && listObserved.matches(observed) then Some(" " * ProseLayout.columns(observed))
    else if !inQuote && !inList && observed.isEmpty then Some("")
    else None

  private val quoteOnly = """^(?:> ?)+$""".r
  private val quoteInList = """^[ ]+> ?(?:> ?)*$""".r
  private val quoteMarks = """^(?:> ?)+""".r
  private val listInQuote = """^(?:> ?)+[ ]*(?:[-*+]|\d{1,9}[.)])[ ]+$""".r
  private val listObserved =
    """^(?:[ ]{0,3}(?:[-*+]|\d{1,9}[.)])(?:[ ]+\[[ xX]\])?[ ]+|\[\^[^\]]+\]:[ ]+|:[ ]+|[ ]*)$""".r

  private def ancestors(node: Node): List[Node] =
    Iterator.unfold(Option(node.getParent)): parent =>
      parent.map(value => (value, Option(value.getParent)))
    .toList

  private def paragraphTokens(paragraph: Node, source: String): List[Token] =
    val kids: List[Node] = children(paragraph)
    val tokens = List.newBuilder[Token]
    var cursor: Int = paragraph.getStartOffset
    var afterBreak: Boolean = false
    val limit: Int = paragraph.getEndOffset

    def emitGap(kid: Node): Unit =
      val gap: String = source.substring(cursor, kid.getStartOffset)
      val dropGap: Boolean =
        (gap.nonEmpty && gap.forall(isGapSpace) && kid.isInstanceOf[SoftLineBreak]) ||
          (afterBreak && gap.forall(ch => isGapSpace(ch) || ch == '>'))
      if !dropGap && gap.nonEmpty then tokens ++= splitText(gap)

    // Kramdown attaches a block IAL only when it stays on its own line.
    // Flexmark keeps that line as a lazy continuation, which would join it or hanging-indent it.
    @tailrec
    def go(rest: List[Node]): Unit =
      blockIalAt(source, cursor, limit) match
        case Some(line, next) =>
          tokens += Token.Isolated(line)
          cursor = next
          afterBreak = true
          go(rest.dropWhile(_.getStartOffset < next))
        case None =>
          rest match
            case Nil => ()
            case kid :: tail =>
              anchorSpan(kid, tail, source) match
                case Some(close, after) =>
                  emitGap(kid)
                  afterBreak = false
                  tokens += Token.Atom(source.substring(kid.getStartOffset, close.getEndOffset))
                  cursor = close.getEndOffset
                  go(after)
                case None =>
                  emitGap(kid)
                  afterBreak = false
                  kid match
                    case _: SoftLineBreak =>
                      tokens += Token.Spaces(" ")
                      afterBreak = true
                    case hard: HardLineBreak =>
                      val chars: String = source.substring(hard.getStartOffset, hard.getEndOffset)
                      tokens += Token.Hard(chars.takeWhile(_ != '\n'))
                      // Quote markers for this line sit in the next gap. The continuation prefix writes them again.
                      afterBreak = true
                    case other =>
                      tokens ++= inlineTokens(other, source)
                  cursor = kid.getEndOffset
                  go(tail)

    go(kids)
    tokens.result()

  private val quotePrefix = """^(?:> ?)+""".r

  private def blockIalAt(source: String, from: Int, limit: Int): Option[(String, Int)] =
    if from >= limit || from >= source.length then None
    else
      val start: Int =
        if source.charAt(from) == '\n' && from + 1 <= limit then from + 1 else from
      if start >= limit || start >= source.length then None
      else
        val nl: Int = source.indexOf('\n', start)
        val end: Int = if nl < 0 || nl > limit then limit else nl
        val line: String = source.substring(start, end)
        if !isBlockIalLine(line) then None
        else
          val next: Int =
            if end < limit && end < source.length && source.charAt(end) == '\n' then end + 1 else end
          Some((line, next))

  private def isBlockIalLine(line: String): Boolean =
    val body: String = quotePrefix.replaceFirstIn(line, "").trim
    body.matches("""\{:[^}]*}""")

  private def isGapSpace(ch: Char): Boolean = ch == ' ' || ch == '\t'

  private def inlineTokens(node: Node, source: String): List[Token] = node match
    case _: Code | _: Link | _: LinkRef | _: Image | _: ImageRef | _: AutoLink | _: MailLink |
         _: HtmlInline | _: HtmlInlineComment | _: HtmlEntity | _: WikiLink | _: WikiImage | _: Footnote |
         _: MarkdownComment.CommentInline =>
      List(Token.Atom(source.substring(node.getStartOffset, node.getEndOffset)))
    case _: Emphasis | _: StrongEmphasis | _: Strikethrough | _: MarkdownHighlight.Highlight =>
      transparent(node, source)
    case _: Text =>
      splitText(source.substring(node.getStartOffset, node.getEndOffset))
    case _: SoftLineBreak =>
      List(Token.Spaces(" "))
    case hard: HardLineBreak =>
      val chars: String = source.substring(hard.getStartOffset, hard.getEndOffset)
      List(Token.Hard(chars.takeWhile(_ != '\n')))
    case _ =>
      inlineSequence(children(node), source)

  private def transparent(node: Node, source: String): List[Token] =
    val kids: List[Node] = children(node)
    if kids.isEmpty then List(Token.Atom(source.substring(node.getStartOffset, node.getEndOffset)))
    else
      val inner: List[Token] = inlineSequence(kids, source)
      val left: String = source.substring(node.getStartOffset, kids.head.getStartOffset)
      val right: String = source.substring(kids.last.getEndOffset, node.getEndOffset)
      ProseLayout.withGlue(inner, left, right)

  // `<a>` and `</a>` are atoms, and the label between them is text, so a wrap would split the label.
  // The whole span is one atom, the same way a Markdown link is.
  private def inlineSequence(nodes: List[Node], source: String): List[Token] = nodes match
    case Nil => Nil
    case head :: tail =>
      anchorSpan(head, tail, source) match
        case Some(close, after) =>
          Token.Atom(source.substring(head.getStartOffset, close.getEndOffset)) :: inlineSequence(after, source)
        case None =>
          inlineTokens(head, source) ::: inlineSequence(tail, source)

  private def anchorSpan(node: Node, tail: List[Node], source: String): Option[(Node, List[Node])] =
    if openingAnchor(slice(node, source)) then closeAnchor(tail, source, 1) else None

  @tailrec
  private def closeAnchor(nodes: List[Node], source: String, depth: Int): Option[(Node, List[Node])] =
    nodes match
      case Nil => None
      case head :: tail =>
        val raw: String = slice(head, source)
        val next: Int =
          if openingAnchor(raw) then depth + 1
          else if closingAnchor(raw) then depth - 1
          else depth
        if next == 0 then Some((head, tail)) else closeAnchor(tail, source, next)

  private def slice(node: Node, source: String): String =
    source.substring(node.getStartOffset, node.getEndOffset)

  private def openingAnchor(raw: String): Boolean =
    val text: String = raw.trim
    text.matches("(?i)<a(?:\\s[^>]*)?>") && !text.endsWith("/>")

  private def closingAnchor(raw: String): Boolean =
    raw.trim.matches("(?i)</a\\s*>")

  private def splitText(text: String): List[Token] =
    def rec(rest: String): List[Token] =
      if rest.isEmpty then Nil
      else
        val (spaces, afterSpaces) = rest.span(isGapSpace)
        if spaces.nonEmpty then Token.Spaces(spaces) :: rec(afterSpaces)
        else
          val (word, afterWord) = afterSpaces.span(ch => !isGapSpace(ch))
          Token.Word(word) :: rec(afterWord)
    rec(text)

  private def children(node: Node): List[Node] =
    Iterator.unfold(Option(node.getFirstChild)): child =>
      child.map(value => (value, Option(value.getNext)))
    .toList

  private def startOfLine(source: String, offset: Int): Int =
    if offset <= 0 then 0
    else
      val newline: Int = source.lastIndexOf('\n', offset - 1)
      if newline < 0 then 0 else newline + 1
