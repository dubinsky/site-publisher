package org.podval.tools.publish.prose

import com.vladsch.flexmark.ast.Text
import com.vladsch.flexmark.html.HtmlRenderer
import com.vladsch.flexmark.html.renderer.{NodeRenderer, NodeRendererContext, NodeRendererFactory, NodeRenderingHandler}
import com.vladsch.flexmark.parser.InlineParser
import com.vladsch.flexmark.parser.Parser
import com.vladsch.flexmark.parser.core.delimiter.Delimiter
import com.vladsch.flexmark.parser.delimiter.{DelimiterProcessor, DelimiterRun}
import com.vladsch.flexmark.util.ast.{DelimitedNode, Node}
import com.vladsch.flexmark.util.data.{DataHolder, MutableDataHolder}
import com.vladsch.flexmark.util.html.HtmlWriter
import com.vladsch.flexmark.util.sequence.BasedSequence
import java.util.HashSet

object MarkdownHighlight extends Parser.ParserExtension with HtmlRenderer.HtmlRendererExtension:
  override def parserOptions(options: MutableDataHolder): Unit = ()

  override def extend(parserBuilder: Parser.Builder): Unit =
    parserBuilder.customDelimiterProcessor(new Processor)

  override def rendererOptions(options: MutableDataHolder): Unit = ()

  override def extend(htmlRendererBuilder: HtmlRenderer.Builder, rendererType: String): Unit =
    if htmlRendererBuilder.isRendererType("HTML") then
      htmlRendererBuilder.nodeRendererFactory(new Factory)

  private[publish] class Highlight(
    private var openingMarker: BasedSequence,
    private var text: BasedSequence,
    private var closingMarker: BasedSequence
  ) extends Node(
    openingMarker.baseSubSequence(openingMarker.getStartOffset, closingMarker.getEndOffset)
  ) with DelimitedNode:
    var colorClass: String = null

    override def getSegments: Array[BasedSequence] = Array(openingMarker, text, closingMarker)

    override def getOpeningMarker: BasedSequence = openingMarker

    override def setOpeningMarker(openingMarker: BasedSequence): Unit =
      this.openingMarker = openingMarker

    override def getText: BasedSequence = text

    override def setText(text: BasedSequence): Unit = this.text = text

    override def getClosingMarker: BasedSequence = closingMarker

    override def setClosingMarker(closingMarker: BasedSequence): Unit =
      this.closingMarker = closingMarker

  private class Processor extends DelimiterProcessor:
    override def getOpeningCharacter: Char = '='

    override def getClosingCharacter: Char = '='

    override def getMinLength: Int = 2

    override def getDelimiterUse(opener: DelimiterRun, closer: DelimiterRun): Int =
      if opener.length == 2 && closer.length == 2 then 2 else 0

    override def canBeOpener(
      before: String,
      after: String,
      leftFlanking: Boolean,
      rightFlanking: Boolean,
      beforeIsPunctuation: Boolean,
      afterIsPunctuation: Boolean,
      beforeIsWhitespace: Boolean,
      afterIsWhiteSpace: Boolean
    ): Boolean = leftFlanking

    override def canBeCloser(
      before: String,
      after: String,
      leftFlanking: Boolean,
      rightFlanking: Boolean,
      beforeIsPunctuation: Boolean,
      afterIsPunctuation: Boolean,
      beforeIsWhitespace: Boolean,
      afterIsWhiteSpace: Boolean
    ): Boolean = rightFlanking

    override def skipNonOpenerCloser: Boolean = false

    override def unmatchedDelimiterNode(inlineParser: InlineParser, delimiter: DelimiterRun): Node = null

    override def process(opener: Delimiter, closer: Delimiter, delimitersUsed: Int): Unit =
      val highlight = new Highlight(
        opener.getTailChars(delimitersUsed),
        BasedSequence.NULL,
        closer.getLeadChars(delimitersUsed)
      )
      opener.moveNodesBetweenDelimitersTo(highlight, closer)
      highlight.getFirstChild match
        case text: Text if text.getChars.length > 0 =>
          val chars: BasedSequence = text.getChars
          val cp: Int = Character.codePointAt(chars, 0)
          val color: String = cp match
            case 0x1f534 => "mark-red"
            case 0x1f7e0 => "mark-orange"
            case 0x1f7e1 => "mark-yellow"
            case 0x1f7e2 => "mark-green"
            case 0x1f535 => "mark-blue"
            case 0x1f7e3 => "mark-purple"
            case _ => null
          if color != null then
            val count: Int = Character.charCount(cp)
            val rest: BasedSequence = chars.subSequence(count, chars.length)
            if rest.length == 0 then text.unlink()
            else text.setChars(rest)
            highlight.colorClass = color
        case _ => ()

  private class Renderer extends NodeRenderer:
    override def getNodeRenderingHandlers: java.util.Set[NodeRenderingHandler[?]] =
      val handlers = new HashSet[NodeRenderingHandler[?]]
      val handler = new NodeRenderingHandler[Highlight](
        classOf[Highlight],
        (node, context, html) => render(node, context, html)
      )
      handlers.add(handler.asInstanceOf[NodeRenderingHandler[?]])
      handlers

    private def render(node: Highlight, context: NodeRendererContext, html: HtmlWriter): Unit =
      if node.colorClass != null then html.attr("class", node.colorClass)
      html.withAttr().tag("mark")
      context.renderChildren(node)
      html.tag("/mark")

  private class Factory extends NodeRendererFactory:
    override def apply(options: DataHolder): NodeRenderer = new Renderer
