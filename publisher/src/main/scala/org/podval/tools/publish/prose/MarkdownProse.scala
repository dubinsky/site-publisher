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
import scala.jdk.CollectionConverters.SeqHasAsJava

import ProseLayout.Token

/** Reflow Markdown by splicing Flexmark offsets back into the original text. */
object MarkdownProse extends ProseFormatter:
  override def kind: ProseKind = ProseKind.Markdown

  override def format(source: String, options: ProseOptions): Either[ProseFailure, String] =
    if source.contains('\r') then Left(ProseFailure.Crlf)
    else FrontMatterFence.withoutFence(source).flatMap: (prefix, body) =>
      val document: Node = parser.parse(body)
      val edits: List[ProseLayout.Edit] = walk(document, body, options)
      ProseLayout.splice(body, edits) match
        case Left(detail) => Left(ProseFailure.Malformed(detail))
        case Right(text) => Right(prefix + text)

  /** Block class names in preorder, for the parse-stability test. */
  def blockPreorder(source: String): Either[ProseFailure, List[String]] =
    if source.contains('\r') then Left(ProseFailure.Crlf)
    else FrontMatterFence.withoutFence(source).map: (_, body) =>
      blocks(parser.parse(body))

  private def blocks(node: Node): List[String] =
    val here: List[String] = if node.isInstanceOf[Block] then List(node.getClass.getSimpleName) else Nil
    here ++ children(node).flatMap(blocks)

  private[publish] val extensionsCommon
    : List[Parser.ParserExtension & HtmlRenderer.HtmlRendererExtension] =
    List(
      DefinitionExtension.create,
      FootnoteExtension.create,
      StrikethroughExtension.create,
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
    // A GFM table does not interrupt a paragraph, so its rows stay in this one.
    // Joining those lines would remove the row breaks.
    if hasTableSeparator(source.substring(start, end)) then None
    else continuation(paragraph, source) match
      case None => None
      case Some(contPrefix) =>
        val lineStart: Int = startOfLine(source, start)
        val already: Int = ProseLayout.columns(source.substring(lineStart, start))
        val tokens: List[Token] = paragraphTokens(paragraph, source)
        val body: String = ProseLayout.layout(tokens, options, already, contPrefix, MarkdownLeadIn.matches)
        val text: String = if source.substring(start, end).endsWith("\n") then body + "\n" else body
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
    kids.foreach: kid =>
      val gap: String = source.substring(cursor, kid.getStartOffset)
      val dropGap: Boolean =
        (gap.nonEmpty && gap.forall(isGapSpace) && kid.isInstanceOf[SoftLineBreak]) ||
          (afterBreak && gap.forall(ch => isGapSpace(ch) || ch == '>'))
      if !dropGap && gap.nonEmpty then tokens ++= splitText(gap)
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
    tokens.result()

  private def isGapSpace(ch: Char): Boolean = ch == ' ' || ch == '\t'

  private def inlineTokens(node: Node, source: String): List[Token] = node match
    case _: Code | _: Link | _: LinkRef | _: Image | _: ImageRef | _: AutoLink | _: MailLink |
         _: HtmlInline | _: HtmlInlineComment | _: HtmlEntity | _: WikiLink | _: WikiImage | _: Footnote =>
      List(Token.Atom(source.substring(node.getStartOffset, node.getEndOffset)))
    case _: Emphasis | _: StrongEmphasis | _: Strikethrough =>
      transparent(node, source)
    case _: Text =>
      splitText(source.substring(node.getStartOffset, node.getEndOffset))
    case _: SoftLineBreak =>
      List(Token.Spaces(" "))
    case hard: HardLineBreak =>
      val chars: String = source.substring(hard.getStartOffset, hard.getEndOffset)
      List(Token.Hard(chars.takeWhile(_ != '\n')))
    case _ =>
      children(node).flatMap(inlineTokens(_, source))

  private def transparent(node: Node, source: String): List[Token] =
    val kids: List[Node] = children(node)
    if kids.isEmpty then List(Token.Atom(source.substring(node.getStartOffset, node.getEndOffset)))
    else
      val inner: List[Token] = kids.flatMap(inlineTokens(_, source))
      val left: String = source.substring(node.getStartOffset, kids.head.getStartOffset)
      val right: String = source.substring(kids.last.getEndOffset, node.getEndOffset)
      ProseLayout.withGlue(inner, left, right)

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
