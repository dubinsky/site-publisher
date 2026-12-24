package org.podval.tools.publish.prose

import com.vladsch.flexmark.ast.Paragraph
import com.vladsch.flexmark.ext.footnotes.{Footnote, FootnoteBlock, FootnoteExtension}
import com.vladsch.flexmark.html.HtmlRenderer
import com.vladsch.flexmark.parser.{InlineParser, InlineParserExtension, InlineParserExtensionFactory, LightInlineParser, Parser}
import com.vladsch.flexmark.util.data.MutableDataHolder
import com.vladsch.flexmark.util.sequence.BasedSequence
import scala.collection.mutable.ListBuffer

/** Obsidian/Pandoc `^[note]` as a FlexMark footnote, numbered with `[^id]`. */
object MarkdownInlineFootnote extends Parser.ParserExtension with HtmlRenderer.HtmlRendererExtension:
  override def parserOptions(options: MutableDataHolder): Unit = ()

  override def extend(parserBuilder: Parser.Builder): Unit =
    parserBuilder.customInlineParserExtensionFactory(new Factory)

  override def rendererOptions(options: MutableDataHolder): Unit = ()

  override def extend(htmlRendererBuilder: HtmlRenderer.Builder, rendererType: String): Unit = ()

  private class Factory extends InlineParserExtensionFactory:
    override def getCharacters: CharSequence = "^"

    override def apply(inlineParser: LightInlineParser): InlineParserExtension = new Extension

    override def getAfterDependents: java.util.Set[Class[?]] = java.util.Set.of()

    override def getBeforeDependents: java.util.Set[Class[?]] = java.util.Set.of()

    override def affectsGlobalScope: Boolean = false

  private class Extension extends InlineParserExtension:
    private val pending: ListBuffer[(FootnoteBlock, BasedSequence)] = ListBuffer.empty

    override def finalizeDocument(inlineParser: InlineParser): Unit =
      var index: Int = 0
      while index < pending.length do
        val (block, inner) = pending(index)
        index += 1
        val paragraph = new Paragraph()
        block.appendChild(paragraph)
        inlineParser.parse(inner, paragraph)
      pending.clear()

    override def finalizeBlock(inlineParser: InlineParser): Unit = ()

    override def parse(inlineParser: LightInlineParser): Boolean =
      val input: BasedSequence = inlineParser.getInput
      val start: Int = inlineParser.getIndex
      if start + 1 >= input.length || input.charAt(start) != '^' || input.charAt(start + 1) != '[' then false
      else if insideBracket(inlineParser) then false
      else MarkdownInlineFootnote.closingBracket(input, start) match
        case -1 => false
        case end =>
          val opening: BasedSequence = input.subSequence(start, start + 2)
          val closing: BasedSequence = input.subSequence(end, end + 1)
          val inner: BasedSequence = input.subSequence(start + 2, end)
          val footnote = new Footnote(opening, BasedSequence.NULL, closing)
          val block = new FootnoteBlock()
          footnote.setFootnoteBlock(block)
          FootnoteExtension.FOOTNOTES.get(inlineParser.getDocument).addFootnoteReference(block, footnote)
          pending += ((block, inner))
          inlineParser.flushTextNode()
          inlineParser.appendNode(footnote)
          inlineParser.setIndex(end + 1)
          true

    private def insideBracket(inlineParser: LightInlineParser): Boolean =
      inlineParser match
        case parser: InlineParser => parser.getLastBracket != null
        case _ => true

  // `]` inside a backtick span does not close the note. `[` / `]` nest. `\]` does not close.
  // An unmatched backtick run is literal text.
  private def closingBracket(input: BasedSequence, open: Int): Int =
    val length: Int = input.length
    var index: Int = open + 2
    var depth: Int = 1
    var closed: Int = -1
    while index < length && closed < 0 do
      val ch: Char = input.charAt(index)
      if ch == '\\' && index + 1 < length && escapable(input.charAt(index + 1)) then
        index += 2
      else if ch == '`' then
        val after: Int = skipCodeSpan(input, index)
        if after >= 0 then index = after
        else index = afterOpeningTicks(input, index)
      else if ch == '[' then
        depth += 1
        index += 1
      else if ch == ']' then
        depth -= 1
        if depth == 0 then closed = index
        else index += 1
      else
        index += 1
    closed

  private def afterOpeningTicks(input: BasedSequence, open: Int): Int =
    val length: Int = input.length
    var index: Int = open
    while index < length && input.charAt(index) == '`' do
      index += 1
    index

  private def skipCodeSpan(input: BasedSequence, open: Int): Int =
    val length: Int = input.length
    var ticks: Int = 0
    var index: Int = open
    while index < length && input.charAt(index) == '`' do
      ticks += 1
      index += 1
    var found: Boolean = false
    while index < length && !found do
      if input.charAt(index) != '`' then index += 1
      else
        var run: Int = 0
        while index < length && input.charAt(index) == '`' do
          run += 1
          index += 1
        if run == ticks then found = true
    if found then index else -1

  private def escapable(ch: Char): Boolean =
    (ch >= '!' && ch <= '/') || (ch >= ':' && ch <= '@') || (ch >= '[' && ch <= '`') || (ch >= '{' && ch <= '~')
