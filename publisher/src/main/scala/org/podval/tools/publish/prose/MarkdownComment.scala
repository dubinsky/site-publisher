package org.podval.tools.publish.prose

import com.vladsch.flexmark.ast.util.Parsing
import com.vladsch.flexmark.ext.gfm.tasklist.TaskListExtension
import com.vladsch.flexmark.html.HtmlRenderer
import com.vladsch.flexmark.html.renderer.{NodeRenderer, NodeRendererFactory, NodeRenderingHandler}
import com.vladsch.flexmark.parser.{InlineParser, InlineParserExtension, InlineParserExtensionFactory, LightInlineParser, Parser}
import com.vladsch.flexmark.parser.block.{
  AbstractBlockParser, AbstractBlockParserFactory, BlockParserFactory, BlockStart, CustomBlockParserFactory,
  MatchedBlockParser, ParserState
}
import com.vladsch.flexmark.parser.block.BlockContinue
import com.vladsch.flexmark.util.ast.{Block, Node, NonRenderingInline}
import com.vladsch.flexmark.util.data.{DataHolder, MutableDataHolder, MutableDataSet}
import com.vladsch.flexmark.util.sequence.BasedSequence
import com.vladsch.flexmark.parser.ListOptions
import java.util.HashSet
import java.util.regex.Pattern
import scala.annotation.tailrec
import scala.collection.mutable.ListBuffer
import scala.jdk.CollectionConverters.ListHasAsScala

/** Obsidian `%%comments%%`. Block spans are deleted before the publishing parse. */
object MarkdownComment extends Parser.ParserExtension with HtmlRenderer.HtmlRendererExtension:
  override def parserOptions(options: MutableDataHolder): Unit = ()

  override def extend(parserBuilder: Parser.Builder): Unit =
    parserBuilder.customBlockParserFactory(new BlockFactory)
    parserBuilder.customInlineParserExtensionFactory(new InlineFactory)

  override def rendererOptions(options: MutableDataHolder): Unit = ()

  override def extend(htmlRendererBuilder: HtmlRenderer.Builder, rendererType: String): Unit =
    if htmlRendererBuilder.isRendererType("HTML") then
      htmlRendererBuilder.nodeRendererFactory(new RenderFactory)

  private val scanOptions = new MutableDataSet
  TaskListExtension.create.parserOptions(scanOptions)
  private val parsing = new Parsing(scanOptions)
  private val codeBlockIndent: Int = Parser.CODE_BLOCK_INDENT.get(scanOptions)
  private val listCodeIndent: Int = Parser.LISTS_CODE_INDENT.get(scanOptions)
  private val newItemCodeIndent: Int = Parser.LISTS_NEW_ITEM_CODE_INDENT.get(scanOptions)
  private val numberedSuffixed: Boolean = Parser.LISTS_NUMBERED_ITEM_MARKER_SUFFIXED.get(scanOptions)
  private val markerSuffixes: Array[String] =
    val listed = ListOptions.get(scanOptions).getItemMarkerSuffixes
    if listed == null then Array.empty[String] else listed

  private val bulletInterruptsParagraph: Boolean = Parser.LISTS_BULLET_ITEM_INTERRUPTS_PARAGRAPH.get(scanOptions)
  private val orderedInterruptsParagraph: Boolean = Parser.LISTS_ORDERED_ITEM_INTERRUPTS_PARAGRAPH.get(scanOptions)
  private val orderedNonOneInterruptsParagraph: Boolean =
    Parser.LISTS_ORDERED_NON_ONE_ITEM_INTERRUPTS_PARAGRAPH.get(scanOptions)
  private val emptyBulletInterruptsParagraph: Boolean =
    Parser.LISTS_EMPTY_BULLET_ITEM_INTERRUPTS_PARAGRAPH.get(scanOptions)
  private val emptyOrderedInterruptsParagraph: Boolean =
    Parser.LISTS_EMPTY_ORDERED_ITEM_INTERRUPTS_PARAGRAPH.get(scanOptions)
  private val emptyOrderedNonOneInterruptsParagraph: Boolean =
    Parser.LISTS_EMPTY_ORDERED_NON_ONE_ITEM_INTERRUPTS_PARAGRAPH.get(scanOptions)
  private val bulletInterruptsItem: Boolean = Parser.LISTS_BULLET_ITEM_INTERRUPTS_ITEM_PARAGRAPH.get(scanOptions)
  private val orderedInterruptsItem: Boolean = Parser.LISTS_ORDERED_ITEM_INTERRUPTS_ITEM_PARAGRAPH.get(scanOptions)
  private val orderedNonOneInterruptsItem: Boolean =
    Parser.LISTS_ORDERED_NON_ONE_ITEM_INTERRUPTS_ITEM_PARAGRAPH.get(scanOptions)
  private val emptyBulletInterruptsItem: Boolean =
    Parser.LISTS_EMPTY_BULLET_ITEM_INTERRUPTS_ITEM_PARAGRAPH.get(scanOptions)
  private val emptyOrderedInterruptsItem: Boolean =
    Parser.LISTS_EMPTY_ORDERED_ITEM_INTERRUPTS_ITEM_PARAGRAPH.get(scanOptions)
  private val emptyOrderedNonOneInterruptsItem: Boolean =
    Parser.LISTS_EMPTY_ORDERED_NON_ONE_ITEM_INTERRUPTS_ITEM_PARAGRAPH.get(scanOptions)

  private val fenceOpen: Pattern = Pattern.compile("^`{3,}(?!.*`)|^~{3,}(?!.*~)")
  private val fenceClose: Pattern = Pattern.compile("^(?:`{3,}|~{3,})(?=[ \\t]*$)")
  private val atxHeading: Pattern = Pattern.compile("^#{1,6}(?:[ \\t]+|$)")
  private val setextHeading: Pattern = Pattern.compile("^(?:=+|-+)[ \\t]*$")
  private val thematicBreak: Pattern =
    Pattern.compile("^(?:(?:\\*[ \\t]*){3,}|(?:_[ \\t]*){3,}|(?:-[ \\t]*){3,})[ \\t]*$")

  private val htmlPatterns: Array[(Pattern, Option[Pattern])] =
    val tags = Parser.HTML_BLOCK_TAGS.get(scanOptions).asScala
    val blockTags = tags.mkString("\\Q", "\\E|\\Q", "\\E")
    val ci = Pattern.CASE_INSENSITIVE
    Array(
      (
        Pattern.compile("^<(?:script|pre|style)(?:\\s|>|$)", ci),
        Some(Pattern.compile("</(?:script|pre|style)>", ci))
      ),
      (Pattern.compile("^<!--"), Some(Pattern.compile("-->"))),
      (Pattern.compile("^<[?]"), Some(Pattern.compile("\\?>"))),
      (Pattern.compile("^<![A-Z]"), Some(Pattern.compile(">"))),
      (Pattern.compile("^<!\\[CDATA\\["), Some(Pattern.compile("\\]\\]>"))),
      (
        Pattern.compile(
          "^</?(?:" + Parsing.XML_NAMESPACE + "(?:" + blockTags + "))(?:\\s|[/]?[>]|$)",
          ci
        ),
        None
      ),
      (
        Pattern.compile("^(?:" + parsing.OPENTAG + "|" + parsing.CLOSETAG + ")\\s*$", ci),
        None
      )
    )

  /** Half-open ranges `[start, end)` covering each block comment, or through EOF when unclosed. */
  private[publish] def blockCommentSpans(body: String): List[(Int, Int)] =
    val spans = ListBuffer.empty[(Int, Int)]
    val frames = ListBuffer.empty[Frame]
    var paragraph: Boolean = false
    var offset: Int = 0

    def dropFrom(at: Int): Unit =
      while frames.length > at do frames.remove(frames.length - 1)

    def note(paragraphChild: Boolean): Unit =
      frames.reverseIterator.collectFirst { case item: ItemFrame => item }.foreach: item =>
        if !item.hasChild then item.openParagraph = paragraphChild
        else if !paragraphChild then item.openParagraph = false
        item.hasChild = true
        item.emptyAfterBlank = false
      paragraph = paragraphChild

    def interrupts(marker: Marker, itemParagraph: Boolean): Boolean =
      val (base, emptyOk) =
        if marker.numbered && marker.number == 1 then
          if itemParagraph then (orderedInterruptsItem, emptyOrderedInterruptsItem)
          else (orderedInterruptsParagraph, emptyOrderedInterruptsParagraph)
        else if marker.numbered then
          if itemParagraph then (orderedNonOneInterruptsItem, emptyOrderedNonOneInterruptsItem)
          else (orderedNonOneInterruptsParagraph, emptyOrderedNonOneInterruptsParagraph)
        else if itemParagraph then (bulletInterruptsItem, emptyBulletInterruptsItem)
        else (bulletInterruptsParagraph, emptyBulletInterruptsParagraph)
      base && (!marker.empty || emptyOk)

    def inItemParagraph: Boolean = paragraph && (frames.lastOption match
      case Some(item: ItemFrame) => item.openParagraph
      case _ => false
    )

    while offset < body.length do
      val nl: Int = body.indexOf('\n', offset)
      val rawEnd: Int = if nl < 0 then body.length else nl
      val lineEnd: Int = if rawEnd > offset && body.substring(offset, rawEnd).endsWith("\r") then rawEnd - 1 else rawEnd
      val line: String = body.substring(offset, lineEnd)
      val opened: Int = scanLine(line)
      if opened >= 0 then
        val start: Int = offset + opened
        val closer: Int = body.indexOf("%%", start + 2)
        val stop: Int = if closer < 0 then body.length else closer + 2
        spans += ((start, stop))
        paragraph = false
        offset =
          if closer < 0 then body.length
          else
            val breakAt: Int = body.indexOf('\n', closer)
            if breakAt < 0 then body.length else breakAt + 1
      else
        offset = if nl < 0 then body.length else nl + 1

    def scanLine(line: String): Int =
      var index: Int = 0
      var column: Int = 0
      var allowList: Boolean = true
      var done: Boolean = false
      var commentAt: Int = -1
      var frameIndex: Int = 0

      while frameIndex < frames.length && !done && commentAt < 0 do
        frames(frameIndex) match
          case fence: FenceFrame =>
            val pos = skip(line, index, column)
            if closesFence(line, pos, fence) then dropFrom(frameIndex)
            done = true
          case html: HtmlFrame =>
            if html.finished then dropFrom(frameIndex)
            else
              val pos = skip(line, index, column)
              if pos.blank && html.closer.isEmpty then
                dropFrom(frameIndex)
                done = true
              else
                html.closer.foreach: pattern =>
                  if pattern.matcher(line).find() then html.finished = true
                done = true
          case _: QuoteFrame =>
            val pos = skip(line, index, column)
            val marker = !pos.blank && pos.indent < codeBlockIndent && line.startsWith(">", pos.index)
            if !marker then
              dropFrom(frameIndex)
              paragraph = false
            else
              var target: Int = column + pos.indent + 1
              if pos.index + 1 < line.length then
                val next: Char = line.charAt(pos.index + 1)
                if next == ' ' || next == '\t' then target += 1
              val moved = moveTo(line, index, column, target)
              index = moved._1
              column = moved._2
              frameIndex += 1
          case item: ItemFrame =>
            val pos = skip(line, index, column)
            if pos.blank then
              item.emptyAfterBlank = !item.hasChild
              item.hadBlank = true
              item.openParagraph = false
              paragraph = false
              index = pos.index
              column = pos.column
              frameIndex += 1
            else
              val contentIndent: Int = item.contentIndent
              if pos.indent >= contentIndent + listCodeIndent then
                item.emptyAfterBlank = false
                val moved = moveTo(line, index, column, column + contentIndent)
                index = moved._1
                column = moved._2
                frameIndex += 1
              else
                val marker = parseMarker(line, pos.index, pos.column, pos.indent)
                if pos.indent >= contentIndent then
                  marker match
                    case Some(found) if paragraph && item.openParagraph && frameIndex == frames.length - 1 && found.empty =>
                      allowList = false
                      item.emptyAfterBlank = false
                      val moved = moveTo(line, index, column, column + contentIndent)
                      index = moved._1
                      column = moved._2
                      frameIndex += 1
                    case Some(_) =>
                      item.emptyAfterBlank = false
                      val moved = moveTo(line, index, column, column + contentIndent)
                      index = moved._1
                      column = moved._2
                      frameIndex += 1
                    case None if item.emptyAfterBlank =>
                      dropFrom(frameIndex)
                      paragraph = false
                    case None =>
                      item.emptyAfterBlank = false
                      val moved = moveTo(line, index, column, column + contentIndent)
                      index = moved._1
                      column = moved._2
                      frameIndex += 1
                else marker match
                  case Some(found) if !item.hadBlank && !interrupts(found, itemParagraph = true) =>
                    item.emptyAfterBlank = false
                    val moved = moveTo(line, index, column, column + pos.indent)
                    index = moved._1
                    column = moved._2
                    frameIndex += 1
                  case _ =>
                    dropFrom(frameIndex)
                    paragraph = false

      // A push that does not advance the column would spin.
      if !done && commentAt < 0 then
        var guard: Int = 0
        var stop: Boolean = false
        while !stop && commentAt < 0 && guard < line.length + 2 do
          guard += 1
          val pos: Pos = skip(line, index, column)
          val beforeIndex: Int = index
          val beforeColumn: Int = column
          val rest: String = if pos.index >= line.length then "" else line.substring(pos.index)
          if pos.blank then
            paragraph = false
            stop = true
          else if pos.indent < codeBlockIndent && letterAt(line, pos.index) then
            note(true)
            stop = true
          else if pos.indent < codeBlockIndent && rest.startsWith("%%") then
            note(false)
            commentAt = pos.index
            stop = true
          else if pos.indent < codeBlockIndent && rest.startsWith(">") then
            note(false)
            frames += new QuoteFrame
            var target: Int = column + pos.indent + 1
            if pos.index + 1 < line.length then
              val next: Char = line.charAt(pos.index + 1)
              if next == ' ' || next == '\t' then target += 1
            val moved = moveTo(line, index, column, target)
            index = moved._1
            column = moved._2
            if index == beforeIndex && column == beforeColumn then stop = true
          else if pos.indent < codeBlockIndent && atxHeading.matcher(rest).find() then
            note(false)
            stop = true
          else if paragraph && setextHeading.matcher(rest).matches() then
            note(false)
            stop = true
          else
            val fence = fenceOpen.matcher(rest)
            if pos.indent < codeBlockIndent && fence.find() then
              val token: String = fence.group(0)
              note(false)
              frames += new FenceFrame(token.charAt(0), token.length)
              stop = true
            else
              val html = htmlAt(line, pos, rest)
              if html.isDefined then
                val frame = new HtmlFrame(html.get._1)
                frame.finished = html.get._2
                note(false)
                frames += frame
                stop = true
              else if pos.indent < codeBlockIndent && thematicBreak.matcher(rest).matches() then
                note(false)
                stop = true
              else
                val marker: Option[Marker] =
                  if allowList && pos.indent < listCodeIndent then parseMarker(line, pos.index, pos.column, pos.indent)
                  else None
                marker match
                  case Some(found) if !paragraph || interrupts(found, inItemParagraph) =>
                    note(false)
                    frames += new ItemFrame(found.column, found.indent, found.length, found.suffixOffset)
                    val moved = moveTo(line, index, column, found.openingColumn)
                    index = moved._1
                    column = moved._2
                    if index == beforeIndex && column == beforeColumn then stop = true
                  case _ if pos.indent >= codeBlockIndent && !paragraph =>
                    note(false)
                    stop = true
                  case _ =>
                    note(true)
                    stop = true
      commentAt

    def htmlAt(line: String, pos: Pos, rest: String): Option[(Option[Pattern], Boolean)] =
      if pos.indent >= codeBlockIndent || rest.isEmpty || rest.charAt(0) != '<' then None
      else
        var found: Option[(Option[Pattern], Boolean)] = None
        var kind: Int = 0
        while kind < htmlPatterns.length && found.isEmpty do
          val (opener, closer) = htmlPatterns(kind)
          val type7: Boolean = kind == htmlPatterns.length - 1
          if !(type7 && paragraph) && opener.matcher(rest).find() then
            val finished: Boolean = closer.exists(pattern => pattern.matcher(line).find())
            found = Some((closer, finished))
          kind += 1
        found

    spans.toList

  private final case class Pos(index: Int, column: Int, blank: Boolean, indent: Int)

  private def skip(line: String, index: Int, column: Int): Pos =
    @tailrec
    def go(i: Int, c: Int): (Int, Int) =
      if i >= line.length then (i, c)
      else
        val ch: Char = line.charAt(i)
        if ch == ' ' then go(i + 1, c + 1)
        else if ch == '\t' then go(i + 1, c + (4 - c % 4))
        else (i, c)
    val (i, c) = go(index, column)
    Pos(i, c, i >= line.length, c - column)

  private def moveTo(line: String, index: Int, column: Int, target: Int): (Int, Int) =
    val pos: Pos = skip(line, index, column)
    val (startIndex, startColumn) =
      if target >= pos.column then (pos.index, pos.column) else (index, column)
    if startColumn >= target then (startIndex, startColumn)
    else
      @tailrec
      def go(i: Int, c: Int): (Int, Int) =
        if i >= line.length || c >= target then
          if c > target then (i - 1, target) else (i, c)
        else
          val ch: Char = line.charAt(i)
          if ch == '\t' then go(i + 1, c + (4 - c % 4))
          else go(i + 1, c + 1)
      go(startIndex, startColumn)

  private final case class Marker(
    column: Int,
    indent: Int,
    length: Int,
    contentOffset: Int,
    suffixOffset: Int,
    numbered: Boolean,
    number: Int,
    empty: Boolean
  ):
    def openingColumn: Int = column + length + contentOffset

  private def parseMarker(line: String, markerIndex: Int, markerColumn: Int, markerIndent: Int): Option[Marker] =
    val rest: String = line.substring(markerIndex)
    val token: Option[(String, Boolean, Int)] =
      if rest.nonEmpty && (rest.charAt(0) == '+' || rest.charAt(0) == '-' || rest.charAt(0) == '*') &&
        (rest.length == 1 || rest.charAt(1) == ' ' || rest.charAt(1) == '\t')
      then Some((rest.take(1), false, 0))
      else
        val (digits, afterDigits) = rest.span(_.isDigit)
        if digits.nonEmpty && digits.length <= 9 && afterDigits.nonEmpty &&
          (afterDigits.charAt(0) == '.' || afterDigits.charAt(0) == ')')
        then
          val length: Int = digits.length + 1
          if rest.length == length || rest.charAt(length) == ' ' || rest.charAt(length) == '\t' then
            Some((rest.take(length), true, digits.toInt))
          else None
        else None
    token.map: (text, numbered, number) =>
      val length: Int = text.length
      val (contentIndex, gapOffset, gapContent) = gap(line, markerIndex + length, markerColumn + length, 0)
      var suffixOffset: Int = gapOffset
      var contentOffset: Int = gapOffset
      var hasContent: Boolean = gapContent
      var indexAfter: Int = contentIndex
      if !hasContent || contentOffset > newItemCodeIndent then
        suffixOffset = 1
        contentOffset = 1
      else if !numbered || numberedSuffixed then
        markerSuffixes.find(suffix => suffix.nonEmpty && line.startsWith(suffix, indexAfter)).foreach: suffix =>
          contentOffset += suffix.length
          indexAfter += suffix.length
          val base: Int = markerColumn + length + suffix.length
          val (afterIndex, afterOffset, afterContent) = gap(line, indexAfter, base, contentOffset)
          hasContent = afterContent
          contentOffset = afterOffset
          indexAfter = afterIndex
          val suffixGap: Int = contentOffset - (gapOffset + suffix.length)
          if !hasContent || suffixGap > newItemCodeIndent then contentOffset = gapOffset + suffix.length + 1
      Marker(
        markerColumn,
        markerIndent,
        length,
        contentOffset,
        suffixOffset,
        numbered,
        number,
        !hasContent
      )

  private def gap(line: String, index: Int, baseColumn: Int, offset0: Int): (Int, Int, Boolean) =
    @tailrec
    def go(i: Int, offset: Int): (Int, Int, Boolean) =
      if i >= line.length then (i, offset, false)
      else
        val ch: Char = line.charAt(i)
        if ch == ' ' then go(i + 1, offset + 1)
        else if ch == '\t' then go(i + 1, offset + (4 - (baseColumn + offset) % 4))
        else (i, offset, true)
    go(index, offset0)

  private def closesFence(line: String, pos: Pos, fence: FenceFrame): Boolean =
    if pos.blank || pos.indent >= codeBlockIndent || pos.index >= line.length || line.charAt(pos.index) != fence.marker then
      false
    else
      val matched = fenceClose.matcher(line.substring(pos.index))
      matched.find() && matched.group(0).length >= fence.length

  private def letterAt(line: String, index: Int): Boolean =
    index < line.length && Character.isLetter(line.codePointAt(index))

  private sealed trait Frame
  private class QuoteFrame extends Frame
  private class ItemFrame(
    val markerColumn: Int,
    val markerIndent: Int,
    val markerLength: Int,
    val suffixOffset: Int
  ) extends Frame:
    var hasChild: Boolean = false
    var emptyAfterBlank: Boolean = false
    var hadBlank: Boolean = false
    var openParagraph: Boolean = false
    def contentIndent: Int = markerIndent + markerLength + suffixOffset

  private class FenceFrame(val marker: Char, val length: Int) extends Frame
  private class HtmlFrame(val closer: Option[Pattern]) extends Frame:
    var finished: Boolean = false

  private[publish] class CommentInline(chars: BasedSequence) extends Node(chars) with NonRenderingInline:
    override def getSegments: Array[BasedSequence] = Node.EMPTY_SEGMENTS

  private class CommentBlock extends Block:
    override def getSegments: Array[BasedSequence] = Node.EMPTY_SEGMENTS

  private class CommentParser extends AbstractBlockParser:
    private val block = new CommentBlock
    private var closed: Boolean = false

    def closeOnOpen(): Unit = closed = true

    override def getBlock: Block = block

    override def isRawText: Boolean = true

    override def closeBlock(state: ParserState): Unit = ()

    override def tryContinue(state: ParserState): BlockContinue =
      if closed then BlockContinue.none
      else
        if state.getLine.indexOf("%%", state.getIndex) >= 0 then closed = true
        BlockContinue.atIndex(state.getLine.length)

  private class BlockFactory extends CustomBlockParserFactory:
    override def getAfterDependents: java.util.Set[Class[?]] = null

    override def getBeforeDependents: java.util.Set[Class[?]] = null

    override def affectsGlobalScope: Boolean = false

    override def apply(options: DataHolder): BlockParserFactory = new ParserFactory

  private class ParserFactory extends AbstractBlockParserFactory(new MutableDataSet):
    override def tryStart(state: ParserState, matchedBlockParser: MatchedBlockParser): BlockStart =
      val line: BasedSequence = state.getLine
      val next: Int = state.getNextNonSpaceIndex
      if state.getIndent < state.getParsing.CODE_BLOCK_INDENT &&
        next + 1 < line.length &&
        line.charAt(next) == '%' &&
        line.charAt(next + 1) == '%'
      then
        val parser = new CommentParser
        if line.indexOf("%%", next + 2) >= 0 then parser.closeOnOpen()
        BlockStart.of(parser).atIndex(line.length)
      else BlockStart.none

  private class InlineFactory extends InlineParserExtensionFactory:
    override def getCharacters: CharSequence = "%"

    override def apply(inlineParser: LightInlineParser): InlineParserExtension = new InlineExtension

    override def getAfterDependents: java.util.Set[Class[?]] = java.util.Set.of()

    override def getBeforeDependents: java.util.Set[Class[?]] = java.util.Set.of()

    override def affectsGlobalScope: Boolean = false

  private class InlineExtension extends InlineParserExtension:
    override def finalizeDocument(inlineParser: InlineParser): Unit = ()

    override def finalizeBlock(inlineParser: InlineParser): Unit = ()

    override def parse(inlineParser: LightInlineParser): Boolean =
      val input: BasedSequence = inlineParser.getInput
      val start: Int = inlineParser.getIndex
      if start + 1 >= input.length || input.charAt(start) != '%' || input.charAt(start + 1) != '%' then false
      else closer(input, start + 2) match
        case None => false
        case Some(end) =>
          inlineParser.flushTextNode()
          inlineParser.appendNode(new CommentInline(input.subSequence(start, end)))
          inlineParser.setIndex(end)
          true

    private def closer(input: BasedSequence, from: Int): Option[Int] =
      @tailrec
      def go(i: Int): Option[Int] =
        if i >= input.length then None
        else
          val ch: Char = input.charAt(i)
          if ch == '\n' || ch == '\r' then None
          else if ch == '\\' && i + 1 < input.length && escapable(input.charAt(i + 1)) then go(i + 2)
          else if ch == '%' && i + 1 < input.length && input.charAt(i + 1) == '%' then Some(i + 2)
          else go(i + 1)
      go(from)

    private def escapable(ch: Char): Boolean =
      (ch >= '!' && ch <= '/') || (ch >= ':' && ch <= '@') || (ch >= '[' && ch <= '`') || (ch >= '{' && ch <= '~')

  private class Renderer extends NodeRenderer:
    override def getNodeRenderingHandlers: java.util.Set[NodeRenderingHandler[?]] =
      val handlers = new HashSet[NodeRenderingHandler[?]]
      val block = new NodeRenderingHandler[CommentBlock](classOf[CommentBlock], (_, _, _) => ())
      val inline = new NodeRenderingHandler[CommentInline](classOf[CommentInline], (_, _, _) => ())
      handlers.add(block.asInstanceOf[NodeRenderingHandler[?]])
      handlers.add(inline.asInstanceOf[NodeRenderingHandler[?]])
      handlers

  private class RenderFactory extends NodeRendererFactory:
    override def apply(options: DataHolder): NodeRenderer = new Renderer
