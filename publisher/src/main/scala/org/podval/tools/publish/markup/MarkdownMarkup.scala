package org.podval.tools.publish.markup

import org.podval.metadata.Language
import org.podval.tools.publish.prose.{MarkdownComment, MarkdownProse, ProseFormatter}
import org.podval.tools.publish.util.Strings
import org.podval.xml.{HtmlXmlWriterConfig, Xml, XmlAttribute, XmlElement}
import org.podval.xml.XmlNode.convertElements
import scala.jdk.CollectionConverters.SeqHasAsJava
import com.vladsch.flexmark.html.HtmlRenderer
import com.vladsch.flexmark.parser.Parser
import com.vladsch.flexmark.util.data.MutableDataSet
import java.io.File
import java.util.Locale
import scala.annotation.tailrec

object MarkdownMarkup extends Markup(
  name = "Markdown",
  extension = "md",
  additionalExtensions = Set("markdown"),
  rendersToXml = false,
  xmlWriterConfig = HtmlXmlWriterConfig,
):
  override def formatter: Option[ProseFormatter] = Some(MarkdownProse)

  private val parser: Parser =
    val data = new MutableDataSet()
    data.set(MarkdownComment.omitBlockParser, java.lang.Boolean.TRUE)
    Parser.builder(data).extensions(MarkdownProse.parserExtensions.asJava).build

  private val renderer: HtmlRenderer = HtmlRenderer
    .builder()
    .extensions(MarkdownProse.extensionsCommon.asJava)
    .build

  // Note: FlexMark Parser and Renderer do not throw exceptions on invalid syntax and such.
  private def parseAndRenderMarkdown(content: String): String =
    val spans: List[(Int, Int)] = MarkdownComment.blockCommentSpans(content)
    val stripped: String =
      spans.reverse.foldLeft(content): (text, span) =>
        val (from, until) = span
        text.substring(0, from) + text.substring(until)
    renderer.render(parser.parse(MarkdownCite.protectEscapedAt(stripped)))

  override def xmlContent(content: String, sourceFile: File): String =
    parseAndRenderMarkdown(content)

  override def process(
    xml: Xml.Element,
    errorReporter: PageErrorReporter
  ): Markup.Processed =
    given Language.Spec = errorReporter.languageSpec
    val result: Xml.Element = replaceLiteralNbsp(xml).transform((element: Xml.Element) =>
      var result: Xml.Element = element
      result = MarkdownWikiBlock.convert(result, errorReporter).getOrElse(result)
      if !result.isA then
        result = result.convertText(MarkdownWikiLink.convert(Seq.empty, _))
      result = convertFootnoteLink(result).getOrElse(result)
      result = convertFootnoteBody(result).getOrElse(result)
      // Same hover as a TEI date. The walk re-enters the wrapped date; `data-calendars` stops it.
      result = TeiDate.convert(result, errorReporter)
      result
    )
    val prepared: Xml.Element = result.transform: element =>
      val children = element.getChildren.filterNot: node =>
        node.asElement.exists: child =>
          HtmlMarkup.headerLevel(child).exists(level => (1 to 6).contains(level)) &&
            PlainText.visible(child, skipNotes = false, skipTips = false).isEmpty
      if children.size == element.getChildren.size then element
      else element.setChildren(children)
    HtmlMarkup.process(
      applyImageSizes(convertTocPlaceholders(convert(MarkdownCite.convertElement(
        Footnote.unwrapLeftovers(prepared, el => el.isElement(XmlElement.Div) && el.hasClass("footnotes"))
      )))),
      errorReporter
    )

  // FlexMark keeps `Alt|100` in the alt. Split on the last `|` and reuse the wiki-embed size rules.
  private def applyImageSizes(element: Xml.Element): Xml.Element =
    element.transform: el =>
      if el.isElement(XmlElement.Img) then sizeFromAlt(el) else el

  private def sizeFromAlt(img: Xml.Element): Xml.Element =
    img.get(XmlAttribute.Alt).fold(img): alt =>
      val (before, suffix) = Strings.split(alt, '|')
      suffix.map(_.trim).filter(_.nonEmpty).flatMap(WikiLink.pixelSize) match
        case None => img
        case Some(size) =>
          val sized: Xml.Element =
            if before.trim.isEmpty then img.remove(XmlAttribute.Alt)
            else img.set(XmlAttribute.Alt, before.trim)
          sized
            .set("width", size.width.toString)
            .set("height", size.height.map(_.toString))

  private[markup] def convert(xml: Xml.Element)(using spec: Language.Spec = Language.English.toSpec): Xml.Element =
    replaceLiteralNbsp(xml).transform((element: Xml.Element) =>
      val children: Xml.Nodes = element.getChildren.convertElements(HtmlMarkup.unwrapSpuriousParagraph)
      convertAdmonition(convertTaskList(element.setChildren(convertDescriptionLists(children))))
    )

  // FlexMark writes `&nbsp;` where it means U+00A0. TagSoup decodes that in `pre`.
  // Code keeps the six characters.
  private def replaceLiteralNbsp(xml: Xml.Element): Xml.Element =
    if xml.isElement(XmlElement.Pre) || xml.isElement(XmlElement.Code) then xml
    else
      xml.setChildren(xml.getChildren.map: node =>
        node.asElement.map(replaceLiteralNbsp).getOrElse:
          node.asText.fold(node): text =>
            Xml.text(text.replace("&nbsp;", "\u00a0"))
      )

  // FlexMark: <li class="task-list-item"><input class="task-list-item-checkbox" …/>&nbsp;text
  private def convertTaskList(element: Xml.Element): Xml.Element =
    if !element.isElement(XmlElement.Ul) && !element.isElement(XmlElement.Ol) then element
    else
      val children: Xml.Nodes = element.getChildren.map: node =>
        node.asElement.filter(_.isElement(XmlElement.Li)).fold(node)(convertFlexMarkItem)
      TaskList.asList(element.setChildren(children))

  // Obsidian core callouts: `> [!type] Title` (optional `+`/`-` fold). FlexMark emits a blockquote.
  private val admonitionMarker = """\[!([A-Za-z0-9_-]+)\]([+-])?[ \t]*""".r

  private def convertAdmonition(element: Xml.Element)(using Language.Spec): Xml.Element =
    if !element.isElement(XmlElement.Blockquote) then element
    else obsidianAdmonition(element).getOrElse(element)

  private def obsidianAdmonition(quote: Xml.Element)(using Language.Spec): Option[Xml.Element] =
    val children: Xml.Nodes = quote.getChildren.filterNot(_.isWhitespace).toList
    for
      first <- children.headOption.flatMap(_.asElement).filter(_.isElement(XmlElement.P))
      (typeName, fold, title, firstBody) <- splitObsidianMarker(first)
    yield Admonition.makeNodes(typeName, title, firstBody ++ children.tail, fold)

  private def splitObsidianMarker(
    paragraph: Xml.Element
  ): Option[(String, Option[Boolean], Xml.Nodes, Xml.Nodes)] =
    val nodes: Xml.Nodes = paragraph.getChildren.toList
    nodes.headOption.flatMap(_.asText).flatMap: text =>
      val nl: Int = text.indexOf('\n')
      val firstLine: String = if nl < 0 then text else text.substring(0, nl)
      val afterNewline: String = if nl < 0 then "" else text.substring(nl + 1)
      admonitionMarker.findPrefixMatchOf(firstLine).map: matched =>
        val typeName: String = matched.group(1).toLowerCase(Locale.ROOT)
        val fold: Option[Boolean] = Option(matched.group(2)).map(_ == "+")
        val titleStart: String = firstLine.substring(matched.end)
        val (title, leftover) =
          if nl >= 0 then
            (trimTitle(titleNodes(titleStart, Seq.empty)), dropLeadingBreaks(
              Option.when(afterNewline.nonEmpty)(Xml.text(afterNewline)).toSeq ++ nodes.tail
            ))
          else takeTitle(titleStart, nodes.tail)
        val firstBody: Xml.Nodes =
          if leftover.isEmpty then Seq.empty
          else Seq(paragraph.setChildren(leftover))
        (typeName, fold, title, firstBody)

  // Title is the rest of the first line, including emphasis, code, and links.
  private def takeTitle(start: String, rest: Xml.Nodes): (Xml.Nodes, Xml.Nodes) =
    def loop(acc: Xml.Nodes, remaining: Xml.Nodes): (Xml.Nodes, Xml.Nodes) =
      remaining match
        case head :: tail =>
          head.asText match
            case Some(text) =>
              val nl: Int = text.indexOf('\n')
              if nl < 0 then loop(acc :+ head, tail)
              else
                val before: String = text.substring(0, nl)
                val after: String = text.substring(nl + 1)
                val title: Xml.Nodes = if before.isEmpty then acc else acc :+ Xml.text(before)
                val leftover: Xml.Nodes =
                  Option.when(after.nonEmpty)(Xml.text(after)).toSeq ++ tail
                (trimTitle(title), dropLeadingBreaks(leftover))
            case None if head.asElement.exists(_.isElement(XmlElement.Br)) =>
              (trimTitle(acc), dropLeadingBreaks(tail))
            case None =>
              loop(acc :+ head, tail)
        case Nil =>
          (trimTitle(acc), Seq.empty)
    loop(titleNodes(start, Seq.empty), rest.toList)

  private def titleNodes(start: String, rest: Xml.Nodes): Xml.Nodes =
    Option.when(start.nonEmpty)(Xml.text(start)).toSeq ++ rest

  private def trimTitle(nodes: Xml.Nodes): Xml.Nodes =
    val trimmedLeft: Xml.Nodes = nodes.dropWhile(_.asText.exists(_.forall(_.isWhitespace)))
    val left: Xml.Nodes = trimmedLeft match
      case head :: tail =>
        head.asText match
          case Some(text) =>
            val stripped: String = text.dropWhile(_.isWhitespace)
            if stripped.isEmpty then tail else Xml.text(stripped) +: tail
          case None => trimmedLeft
      case other => other
    val reversed: Xml.Nodes = left.reverse.dropWhile(_.asText.exists(_.forall(_.isWhitespace)))
    val right: Xml.Nodes = reversed match
      case head :: tail =>
        head.asText match
          case Some(text) =>
            val stripped: String = text.reverse.dropWhile(_.isWhitespace).reverse
            if stripped.isEmpty then tail.reverse else (Xml.text(stripped) +: tail).reverse
          case None => reversed.reverse
      case Nil => Seq.empty
    right.filterNot(_.isWhitespace)

  @tailrec
  private def dropLeadingBreaks(nodes: Xml.Nodes): Xml.Nodes =
    nodes match
      case head :: tail if head.isWhitespace => dropLeadingBreaks(tail)
      case head :: tail if head.asElement.exists(_.isElement(XmlElement.Br)) => dropLeadingBreaks(tail)
      case other => other

  private def convertFlexMarkItem(li: Xml.Element): Xml.Element =
    val rest: Xml.Nodes = li.getChildren.dropWhile(isIgnorablePrefix)
    rest.headOption.flatMap(_.asElement).filter(TaskList.isCheckbox) match
      case Some(box) => TaskList.asItem(li, box, stripLeadingNbsp(rest.tail))
      case None => li

  private def isIgnorablePrefix(node: Xml.Node): Boolean =
    node.asText.exists(_.forall(c => c.isWhitespace || c == '\u00a0'))

  private def stripLeadingNbsp(nodes: Xml.Nodes): Xml.Nodes =
    nodes.headOption.flatMap(_.asText) match
      case Some(text) if text.nonEmpty && (text.charAt(0) == '\u00a0' || text.charAt(0).isWhitespace) =>
        val trimmed: String = text.dropWhile(c => c == '\u00a0' || c.isWhitespace)
        if trimmed.isEmpty then nodes.tail
        else Xml.text(trimmed) +: nodes.tail
      case _ => nodes

  private val glossaryIal = """\{:\s*\.glossary\s*\}""".r

  private def convertDescriptionLists(nodes: Xml.Nodes): Xml.Nodes =
    var result: Xml.Nodes = Nil
    var rest: Xml.Nodes = nodes.toList
    while rest.nonEmpty do
      val node: Xml.Node = rest.head
      rest = rest.tail
      node.asElement.filter(_.isElement(XmlElement.Dl)) match
        case Some(dl) =>
          val (isGlossary, remaining) = consumeGlossaryMarker(dl, rest)
          rest = remaining
          result = result :+ (if isGlossary then convertDl(dl) else dl)
        case None =>
          result = result :+ node
    result

  private def consumeGlossaryMarker(
    dl: Xml.Element,
    rest: Xml.Nodes
  ): (Boolean, Xml.Nodes) =
    val markedOnDl: Boolean = dl.hasClass("glossary")
    val (_, remaining) = rest.span(_.isWhitespace)
    remaining.headOption.flatMap(_.asElement).filter(isGlossaryIal) match
      case Some(_) => (true, remaining.tail)
      case None => (markedOnDl, rest)

  private def isGlossaryIal(element: Xml.Element): Boolean =
    element.isElement(XmlElement.P) && glossaryIal.matches(element.getText.trim)

  private def convertDl(dl: Xml.Element): Xml.Element =
    dl.setChildren(DescriptionList.groupItems(dl.getChildren, Glossary.ItemClass, takeTermId))
      .setClasses(dl.getClasses.filterNot(_ == "glossary"))
      .add(Glossary.ListClass)

  private def takeTermId(dt: Xml.Element): (Option[String], Xml.Element) =
    val explicit: Option[String] = dt.getId.filter(_.nonEmpty)
    val term: Xml.Element = if explicit.isEmpty then dt else dt.remove(XmlAttribute.Id)
    (Glossary.termId(explicit, term.getText), term)

  // Note: without FootnotesExtension, FlexMark treats footnotes as links,
  // and by the time we get to `convertFootnotes()` footnotes are gone -
  // and convertMarkdownFootnotes() does not work.
  // To process footnotes in Markdown markup correctly, I have to enable FootnotesExtension -
  // and convert its output to the form Markup understands (in convertFootnoteLink() and convertFootnoteBody()).

  // From:
  //   <sup id="fnref-N"><a class="footnote-ref" href="#fn-N">N</a></sup>
  // To:
  //   <a class="footnote-link" footnote-correlation-id="N"/>
  private def convertFootnoteLink(element: Xml.Element): Option[Xml.Element] =
    if !element.isElement(XmlElement.Sup) then None else
      for correlationId <- element.childElements
        .find(_.hasClass("footnote-ref"))
        .map(_.getText)
      yield
        Footnote.link(correlationId)

  // From (FlexMark always wraps the note in <p>, then a sibling backref):
  //   <li id="fn-N">
  //     <p>Footnote Body</p>
  //     <a class="footnote-backref" href="#fnref-N">↩</a>
  //   </li>
  // To:
  //   <span class="footnote" footnote-correlation-id="N">Footnote Body</span>
  private def convertFootnoteBody(element: Xml.Element): Option[Xml.Element] =
    if !element.isElement(XmlElement.Li) then None else
      for
        correlationId <- element
          .getId
          .flatMap: id =>
            Option.when(id.startsWith("fn-"))(id.substring("fn-".length))
        body <- element.childElements
          .find(_.hasClass("footnote-backref"))
          .map(backLink => unwrapFootnoteParagraphs(element.getChildren.takeWhile(_ ne backLink)))
      yield
        Footnote.body(correlationId, body)

  // convert() unwraps lone <p> in td/li/dd, but this <li> is already a footnote span by then.
  private def unwrapFootnoteParagraphs(body: Xml.Nodes): Xml.Nodes =
    val paras: List[Xml.Element] = body
      .filterNot(_.isWhitespace)
      .toList
      .flatMap(_.asElement.filter(_.isElement(XmlElement.P)))
    val significant: Int = body.count(node => !node.isWhitespace)
    if paras.isEmpty || paras.length != significant then body
    else paras.map(_.getChildren).reduce((a, b) => a ++ Seq(Xml.text(" ")) ++ b)

  // Top-level children of the Markdown wrapper only: not lists, quotes, or code.
  // First match wins (`insertToc` also replaces only the first placeholder).
  private def convertTocPlaceholders(root: Xml.Element): Xml.Element =
    var found: Boolean = false
    root.setChildren(root.getChildren.map: node =>
      if found then node
      else node.asElement.filter(isTocSource).map: _ =>
        found = true
        Toc.placeholder
      .getOrElse(node)
    )

  private def isTocSource(element: Xml.Element): Boolean =
    isKramdownTocList(element) || isBracketToc(element)

  // FlexMark leaves Kramdown `{:toc}` on the last item: `<li>seed {:toc}</li>`.
  private def isKramdownTocList(element: Xml.Element): Boolean =
    (element.isElement(XmlElement.Ul) || element.isElement(XmlElement.Ol)) &&
    element.childElements.exists: item =>
      item.isElement(XmlElement.Li) && item.getText.trim.endsWith("{:toc}")

  // Typora / GitLab `[TOC]` as a whole paragraph, not a link or `[TOC]:` reference.
  private def isBracketToc(element: Xml.Element): Boolean =
    element.isElement(XmlElement.P) &&
    element.getChildren.filterNot(_.isWhitespace).toList.match
      case List(node) =>
        node.asText.exists(_.trim.equalsIgnoreCase("[TOC]"))
      case _ =>
        false
