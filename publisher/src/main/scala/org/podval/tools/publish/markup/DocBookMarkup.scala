package org.podval.tools.publish.markup

import org.podval.metadata.Language
import org.podval.tools.publish.util.{Files, IdGenerator}
import org.podval.xml.{Xml, XmlAttribute, XmlElement}
import org.podval.xml.XmlNode.flatMapNodes
import java.io.File
import java.util.Locale

object DocBookMarkup extends Markup(
  name = "DocBook",
  xmlWriterConfig = DocBookXmlWriterConfig,
  rendersToXml = true,
  extension = XmlMarkup.extension
):
  private[publish] val db2Html: Xml2Html = Xml2Html("db")

  override def rootElements: Set[String] = XmlRoot.docBookLocalNames

  private val sectionElements: Set[String] = Set(
    "section", "sect1", "sect2", "sect3", "sect4", "sect5", "simplesect",
    "chapter", "appendix", "preface"
  )

  private val linkElements: Set[String] = Set(
    "link", "ulink", "xref", "olink", "biblioref", "footnoteref"
  )

  private val infoElements: Set[String] = Set(
    "info", "articleinfo", "bookinfo", "chapterinfo", "appendixinfo", "prefaceinfo",
    "partinfo", "setinfo", "refentryinfo"
  )

  private val wrapperElements: Set[String] = Set(
    "tgroup", "mediaobject", "inlinemediaobject", "imageobject", "videoobject", "audioobject"
  )

  override def xmlContent(content: String, sourceFile: File): String = content

  override def process(
    xml: Xml.Element,
    errorReporter: PageErrorReporter
  ): Markup.Processed =
    given Language.Spec = errorReporter.languageSpec
    val footnoteCorrelationIds: IdGenerator = IdGenerator("")
    val coNumbers: IdGenerator = IdGenerator("")
    val targetTitles: Map[String, String] = collectTargetTitles(xml)
    DialectConvert.process(
      xml,
      documentTitle,
      element =>
        DialectWalk.transform(element)(el => convertSpecial(db2Html.convert(el), renameSections = true, errorReporter, targetTitles)),
      stripDocumentTitle,
      identity,
      stripped =>
        val footnoteIds: Set[String] = footnoteDefinitionIds(stripped)
        val biblIds: Set[String] = bibliographyEntryIds(stripped)
        stripped.rewrite(
          (element, parent) =>
            walk(
              element,
              parent,
              isRoot = parent.isEmpty,
              footnoteCorrelationIds,
              coNumbers,
              footnoteIds,
              biblIds,
              targetTitles,
              errorReporter
            ),
          stopAtCode = false
        ),
      markHeadedDivs
    )

  private def walk(
    element: Xml.Element,
    parent: Option[Xml.Element],
    isRoot: Boolean,
    footnoteCorrelationIds: IdGenerator,
    coNumbers: IdGenerator,
    footnoteIds: Set[String],
    biblIds: Set[String],
    targetTitles: Map[String, String],
    errorReporter: PageErrorReporter
  )(using Language.Spec): Xml.Rewrite =
    val renameSections: Boolean = !isRoot || !element.getName.localNameIn(rootElements)
    val converted: Xml.Element = convertSpecial(db2Html.convert(element), renameSections, errorReporter, targetTitles)
    DialectRewrite.walk(
      converted,
      parent,
      child =>
        walk(
          child,
          Some(converted),
          isRoot = false,
          footnoteCorrelationIds,
          coNumbers,
          footnoteIds,
          biblIds,
          targetTitles,
          errorReporter
        ),
      ready =>
        val footnote: Option[Xml.Nodes] =
          if Footnote.inVerbatim(parent) then None
          else convertFootnote(ready, footnoteCorrelationIds)
        footnote.orElse(convertFootnoteRef(ready, footnoteIds)).orElse(convertCo(ready, coNumbers)),
      Seq(
        convertGlossary,
        convertVariableList,
        convertAdmonition,
        convertAside,
        convertQuote,
        convertFigure,
        el => convertVideo(el, errorReporter),
        convertCalloutList,
        convertBibliography,
        convertCitation,
        el => convertCiteLink(el, biblIds)
      ),
      convertCode,
      Seq(_)
    )

  // Transform is parent-first, so this is a second pass after convert.
  private def markHeadedDivs(xml: Xml.Element): Xml.Element =
    DialectWalk.transform(xml): element =>
      Section.markHeaded(element, isDbTitle)

  private def isDbTitle(element: Xml.Element): Boolean =
    db2Html.is(element, XmlElement.Title)

  private def collectTargetTitles(root: Xml.Element): Map[String, String] =
    DialectWalk.gather(root): el =>
      for
        id <- el.xmlId.filter(_.nonEmpty)
        title <- elementTitle(el)
        text = title.getText.replaceAll("\\s+", " ").trim
        if text.nonEmpty
      yield id -> text
    .foldLeft(Map.empty[String, String]): (acc, pair) =>
      if acc.contains(pair._1) then acc else acc.updated(pair._1, pair._2)

  private def elementTitle(element: Xml.Element): Option[Xml.Element] =
    val children: Seq[Xml.Element] = element.childElements
    children.find(isDbTitle).orElse:
      children.filter(el => el.getName.localNameIn(infoElements))
        .flatMap(_.childElements.find(isDbTitle))
        .headOption

  private def documentTitle(root: Xml.Element): Option[Xml.Element] =
    elementTitle(root)

  private def stripDocumentTitle(root: Xml.Element, title: Xml.Element): Xml.Element =
    if root.getChildren.exists(_ eq title) then
      root.setChildren(root.getChildren.filterNot(_ eq title))
    else
      root.setChildren(root.getChildren.flatMapNodes: node =>
        node.asElement.filter(el => el.getName.localNameIn(infoElements)) match
          case Some(info) if info.getChildren.exists(_ eq title) =>
            val stripped: Xml.Element = info.setChildren(info.getChildren.filterNot(_ eq title))
            if stripped.getChildren.forall(_.isWhitespace) then Seq.empty else Seq(stripped)
          case _ =>
            Seq(node)
    )

  private def convertSpecial(
    element: Xml.Element,
    renameSections: Boolean,
    errorReporter: PageErrorReporter,
    targetTitles: Map[String, String]
  ): Xml.Element =
    val spanned: Xml.Element =
      if element.isNamed("table") || element.isNamed("informaltable") then
        applyCalsSpans(element, errorReporter)
      else element
    val el: Xml.Element = spanned.setChildren(flattenWrappers(spanned.getChildren))
    el.getName.qName match
      case "para" | "simpara" =>
        el.renameKeepingClass("p")

      case "emphasis" | "phrase" =>
        convertEmphasis(el)

      case "itemizedlist" =>
        el.renameKeepingClass("ul")

      case "orderedlist" =>
        el.renameKeepingClass("ol")

      case "listitem" =>
        el.renameKeepingClass("li")

      case name if linkElements.contains(name) =>
        // `renameKeepingClass` would add class `link`, which is the section permalink class.
        val linked: Xml.Element = copyLinkHref(el)
        val tagged: Xml.Element =
          if name == "link" then linked.rename("a") else linked.renameKeepingClass("a")
        fillEmptyLink(tagged, isXref = name == "xref", targetTitles)

      case "imagedata" =>
        el.copyAttribute("fileref", "src").renameKeepingClass("img")

      case "videodata" | "audiodata" =>
        el.copyAttribute("fileref", "src")

      case "row" =>
        el.renameKeepingClass("tr")

      case "entry" =>
        copyMorerows(el, errorReporter).renameKeepingClass("td")

      case "informaltable" =>
        el.renameKeepingClass("table")

      case "subscript" =>
        el.renameKeepingClass("sub")

      case "superscript" =>
        el.renameKeepingClass("sup")

      case "quote" =>
        el.renameKeepingClass("q")

      case name if renameSections && sectionElements.contains(name) =>
        el.renameKeepingClass("div")

      case _ =>
        el

  private def convertEmphasis(element: Xml.Element): Xml.Element =
    element.get(XmlAttribute.Role).map(_.trim.toLowerCase(Locale.ROOT)) match
      case Some("bold") | Some("strong") =>
        element.renameKeepingClass("strong")
      case Some("strikethrough") | Some("line-through") =>
        element.renameKeepingClass("del")
      case _ if element.isNamed("emphasis") =>
        element.renameKeepingClass("em")
      case _ =>
        element

  private def copyLinkHref(element: Xml.Element): Xml.Element =
    dbHref(element).fold(element)(element.setHref)

  private def dbHref(element: Xml.Element): Option[String] =
    element.getNonEmpty(XmlAttribute.Href)
      .orElse(element.getNonEmpty("xlink:href"))
      .orElse(element.getNonEmpty("url"))
      .orElse(element.getNonEmpty("linkend").map(asHrefFragment))

  private def asHrefFragment(value: String): String =
    if value.startsWith("#") then value else s"#$value"

  private def fillEmptyLink(
    element: Xml.Element,
    isXref: Boolean,
    targetTitles: Map[String, String]
  ): Xml.Element =
    if !element.isA || !element.getChildren.forall(_.isWhitespace) then element
    else
      val id: Option[String] = element.getHref.flatMap(Link.sameDocumentId)
      val label: Option[String] =
        element.getNonEmpty("xreflabel")
          .orElse(if isXref then id.flatMap(targetTitles.get) else None)
          .orElse(id)
      label.fold(element)(element.setText)

  private def applyCalsSpans(table: Xml.Element, errorReporter: PageErrorReporter): Xml.Element =
    val hasTgroup: Boolean = table.childElements.exists(_.isNamed("tgroup"))
    if !hasTgroup then applyCalsSpansInScope(table, errorReporter)
    else
      table.setChildren(table.getChildren.map: node =>
        node.asElement match
          case Some(child) if child.isNamed("tgroup") => applyCalsSpansInScope(child, errorReporter)
          case _ => node
      )

  private def applyCalsSpansInScope(scope: Xml.Element, errorReporter: PageErrorReporter): Xml.Element =
    var nextCol: Int = 1
    var colIndex: Map[String, Int] = Map.empty
    scope.childElements.filter(_.isNamed("colspec")).foreach: colspec =>
      val num: Int = colspec.getNonEmpty("colnum").flatMap(_.toIntOption).filter(_ > 0).getOrElse(nextCol)
      colspec.getNonEmpty("colname").foreach: name =>
        colIndex = colIndex.updated(name, num)
      nextCol = num + 1

    var spans: Map[String, (Int, Int)] = Map.empty
    scope.childElements.filter(_.isNamed("spanspec")).foreach: spanspec =>
      (spanspec.getNonEmpty("spanname"), spanspec.getNonEmpty("namest"), spanspec.getNonEmpty("nameend")) match
        case (Some(spanName), Some(startName), Some(endName)) =>
          (colIndex.get(startName), colIndex.get(endName)) match
            case (Some(start), Some(end)) if end >= start =>
              spans = spans.updated(spanName, (start, end))
            case (None, _) =>
              errorReporter.error(PageErrorKind.InvalidAttribute, s"unknown @namest '$startName' in spanspec '$spanName'")
            case (_, None) =>
              errorReporter.error(PageErrorKind.InvalidAttribute, s"unknown @nameend '$endName' in spanspec '$spanName'")
            case (Some(start), Some(end)) =>
              errorReporter.error(PageErrorKind.InvalidAttribute, s"reversed span '$spanName' ($start..$end)")
        case _ =>

    if colIndex.isEmpty && spans.isEmpty &&
      !scope.gather(el => Option.when(
        el.isNamed("entry") && (el.getNonEmpty("spanname").isDefined || el.getNonEmpty("namest").isDefined || el.getNonEmpty("nameend").isDefined)
      )(el)).nonEmpty
    then scope
    else
      def rewriteChildren(el: Xml.Element): Xml.Element =
        el.setChildren(el.getChildren.map: node =>
          node.asElement match
            case Some(child) if child.isNamed("table") || child.isNamed("informaltable") || child.isNamed("tgroup") =>
              child
            case Some(child) if child.isNamed("entry") =>
              rewriteChildren(applyEntryColspan(child, colIndex, spans, errorReporter))
            case Some(child) =>
              rewriteChildren(child)
            case None =>
              node
        )
      rewriteChildren(scope)

  private def applyEntryColspan(
    entry: Xml.Element,
    colIndex: Map[String, Int],
    spans: Map[String, (Int, Int)],
    errorReporter: PageErrorReporter
  ): Xml.Element =
    val resolved: Option[(Int, Int)] =
      entry.getNonEmpty("spanname") match
        case Some(spanName) =>
          spans.get(spanName) match
            case found @ Some(_) => found
            case None =>
              errorReporter.error(PageErrorKind.InvalidAttribute, s"unknown @spanname '$spanName'")
              None
        case None =>
          (entry.getNonEmpty("namest"), entry.getNonEmpty("nameend")) match
            case (Some(startName), Some(endName)) =>
              (colIndex.get(startName), colIndex.get(endName)) match
                case (Some(start), Some(end)) if end >= start => Some((start, end))
                case (None, _) =>
                  errorReporter.error(PageErrorKind.InvalidAttribute, s"unknown @namest '$startName'")
                  None
                case (_, None) =>
                  errorReporter.error(PageErrorKind.InvalidAttribute, s"unknown @nameend '$endName'")
                  None
                case (Some(start), Some(end)) =>
                  errorReporter.error(PageErrorKind.InvalidAttribute, s"reversed column span '$startName'..'$endName'")
                  None
            case (Some(startName), None) =>
              errorReporter.error(PageErrorKind.InvalidAttribute, s"@namest '$startName' without @nameend")
              None
            case (None, Some(endName)) =>
              errorReporter.error(PageErrorKind.InvalidAttribute, s"@nameend '$endName' without @namest")
              None
            case (None, None) =>
              None
    resolved match
      case Some((start, end)) if end > start => entry.set("colspan", (end - start + 1).toString)
      case _ => entry

  private def copyMorerows(element: Xml.Element, errorReporter: PageErrorReporter): Xml.Element =
    element.getNonEmpty("morerows") match
      case None => element
      case Some(raw) =>
        raw.toIntOption.filter(_ > 0) match
          case Some(n) => element.set("rowspan", (n + 1).toString)
          case None =>
            errorReporter.error(PageErrorKind.InvalidAttribute, s"invalid @morerows '$raw'")
            element

  // CALS `tgroup` is not HTML; mediaobject wrappers are not either.
  private def flattenWrappers(nodes: Xml.Nodes): Xml.Nodes =
    nodes.flatMap: node =>
      node.asElement match
        case Some(el) if el.getName.localNameIn(wrapperElements) => flattenWrappers(el.getChildren)
        case Some(el) if el.isNamed("colspec") || el.isNamed("spanspec") => Seq.empty
        case _ => Seq(node)

  // `@label` is the same visible marker as TEI `@n`.
  private def convertFootnote(element: Xml.Element, correlationIds: IdGenerator): Option[Xml.Nodes] =
    if !element.isNamed("footnote") then None
    else
      val correlationId: String = element.xmlId.getOrElse(correlationIds.generate())
      val marker: Option[String] = element.get("label")
      Some(Footnote.pair(correlationId, element.getChildren, marker))

  private def footnoteDefinitionIds(xml: Xml.Element): Set[String] =
    DialectWalk.gather(xml)(el => Option.when(el.isNamed("footnote"))(el.xmlId).flatten).toSet

  private def convertFootnoteRef(element: Xml.Element, footnoteIds: Set[String]): Option[Xml.Nodes] =
    if !element.isA || !element.hasClass("footnoteref") then None
    else
      val fragment: Option[String] = element.getHref.flatMap(Link.sameDocumentId)
      fragment.filter(footnoteIds.contains).map(id => Seq(Footnote.link(id)))

  private def convertGlossary(element: Xml.Element): Xml.Element =
    if !(element.isNamed("glosslist") || element.isNamed("glossary")) || Glossary.isList(element) then
      element
    else if !element.childElements.exists(_.isNamed("glossdiv")) then
      val titles: Xml.Nodes = element.getChildren.filter(node => node.asElement.exists(isDbTitle))
      val entries: Seq[Xml.Element] = DialectWalk.gather(element): el =>
        Option.when(el.isNamed("glossentry"))(convertGlossEntry(el))
      val dl: Xml.Element = Xml.element(XmlElement.Dl).add(Glossary.ListClass).setChildren(entries)
      if titles.isEmpty then dl else Xml.element(XmlElement.Div).setChildren(titles ++ Seq(dl))
    else
      Xml.element(XmlElement.Div).setId(element.xmlId).setChildren(convertGlossaryChildren(element.getChildren))

  private def convertGlossaryChildren(nodes: Xml.Nodes): Xml.Nodes =
    val out: scala.collection.mutable.Buffer[Xml.Node] = scala.collection.mutable.Buffer.empty
    val pendingEntries: scala.collection.mutable.Buffer[Xml.Element] = scala.collection.mutable.Buffer.empty
    def flushEntries(): Unit =
      if pendingEntries.nonEmpty then
        out += Xml.element(XmlElement.Dl).add(Glossary.ListClass).setChildren(pendingEntries.toSeq)
        pendingEntries.clear()
    nodes.foreach: node =>
      node.asElement match
        case Some(el) if el.isNamed("glossentry") =>
          pendingEntries += convertGlossEntry(el)
        case Some(el) if el.isNamed("glossdiv") =>
          flushEntries()
          out += Xml.element(XmlElement.Div).setId(el.xmlId).setChildren(convertGlossaryChildren(el.getChildren))
        case Some(el) if isDbTitle(el) =>
          flushEntries()
          out += el
        case _ =>
    flushEntries()
    out.toSeq

  private def convertGlossEntry(entry: Xml.Element): Xml.Element =
    val term: Option[Xml.Element] = entry.childNamed("glossterm")
    val definition: Option[Xml.Element] = entry.childNamed("glossdef")
    Glossary.entry(
      entry.xmlId.orElse(term.flatMap(_.xmlId)),
      term.fold(Seq.empty)(_.getChildren.filterNot(_.isWhitespace)),
      definition.map(_.getChildren.filterNot(_.isWhitespace))
    )

  private def convertVariableList(element: Xml.Element): Xml.Element =
    if !element.isNamed("variablelist") then element
    else
      val items: Xml.Nodes = element.getChildren.flatMap: node =>
        node.asElement.filter(_.isNamed("varlistentry")) match
          case Some(entry) => convertVarListEntry(entry)
          case None => Seq(node)
      Xml.element(XmlElement.Dl).setChildren(items)

  private def convertVarListEntry(entry: Xml.Element): Xml.Nodes =
    val children: Seq[Xml.Element] = entry.childElements
    val dts: Seq[Xml.Element] = children.filter(_.isNamed("term")).map: term =>
      Xml.element(XmlElement.Dt).setChildren(term.getChildren.filterNot(_.isWhitespace))
    val dds: Seq[Xml.Element] = children.filter(_.isNamed("listitem")).map: item =>
      Xml.element(XmlElement.Dd).setChildren(item.getChildren.filterNot(_.isWhitespace))
    dts ++ dds

  private def convertAdmonition(element: Xml.Element)(using Language.Spec): Xml.Element =
    Admonition.convert(element, _.getName.localNameIn(Admonition.Kind.names)): element =>
      val children: Xml.Nodes = element.getChildren.filterNot(_.isWhitespace)
      val (titleEl, body) = MarkupSplit.titleAndBody(children, isDbTitle)
      val title: Option[String] = titleEl.map(_.getText.trim).filter(_.nonEmpty)
      Admonition.make(element.getName.qName, title, body).setId(element.xmlId)

  private def convertAside(element: Xml.Element): Xml.Element =
    Aside.convert(element, _.isNamed("sidebar")): element =>
      val children: Xml.Nodes = element.getChildren.filterNot(_.isWhitespace)
      val (titleEl, body) = MarkupSplit.titleAndBody(children, isDbTitle)
      val title: Option[String] = titleEl.map(_.getText.trim).filter(_.nonEmpty)
      Aside.make(title, body).setId(element.xmlId)

  private def convertQuote(element: Xml.Element): Xml.Element =
    Quote.convert(element, el => el.isElement(XmlElement.Blockquote) || el.isNamed("epigraph")): element =>
      val children: Xml.Nodes = element.getChildren.filterNot(_.isWhitespace)
      val (titleEl, rest) = MarkupSplit.titleAndBody(children, isDbTitle)
      val attribution: Xml.Nodes = rest.filter(node => node.asElement.exists(_.isNamed("attribution")))
      val body: Xml.Nodes = rest.filterNot(node => attribution.exists(_ eq node))
      val title: Option[String] = titleEl.map(_.getText.trim).filter(_.nonEmpty)
      val attribNodes: Xml.Nodes = attribution.flatMap: node =>
        node.asElement.fold(Seq(node))(_.getChildren.filterNot(_.isWhitespace))
      Quote.make(title, attribNodes, body).setId(element.xmlId)

  private def convertFigure(element: Xml.Element): Xml.Element =
    Figure.convert(element, el => el.isNamed("figure") || el.isNamed("informalfigure")): element =>
      Figure.fromCaptions(element, _.filter: node =>
        node.asElement.exists(el => isDbTitle(el) || el.isNamed("caption"))
      )

  private def convertVideo(element: Xml.Element, errorReporter: PageErrorReporter): Xml.Element =
    if !element.isNamed("videodata") then element
    else
      val src: Option[String] =
        element.get(XmlAttribute.Src).orElse(element.get("fileref")).map(_.trim).filter(_.nonEmpty)
      src.fold(element): href =>
        Video.embedSrc(href) match
          case Some(embed) =>
            given Language.Spec = errorReporter.languageSpec
            val title: String = element.getNonEmpty(XmlAttribute.Title).getOrElse(Video.defaultTitle(embed))
            Xml.element("iframe")
              .add(Video.EmbedClass)
              .set(XmlAttribute.Src, embed)
              .set(XmlAttribute.Title, title)
          case None =>
            val label: String = Files.lastSegment(href)
            Video.make(href, label).setId(element.xmlId)

  private def convertCalloutList(element: Xml.Element): Xml.Element =
    if !element.isNamed("calloutlist") || Callout.isList(element) then element
    else
      val items: Xml.Nodes = element.getChildren.flatMap: node =>
        node.asElement.filter(_.isNamed("callout")) match
          case Some(callout) =>
            Seq(Xml.element(XmlElement.Li).setChildren(callout.getChildren.filterNot(_.isWhitespace)))
          case None =>
            Seq(node)
      Xml.element(XmlElement.Ol).add(Callout.ListClass).setChildren(items)

  private def convertCo(element: Xml.Element, coNumbers: IdGenerator): Option[Xml.Nodes] =
    if !element.isNamed("co") then None
    else
      val number: String =
        element.getNonEmpty("label").getOrElse(coNumbers.generate())
      Some(Seq(Callout.marker(number)))

  private def bibliographyEntryIds(xml: Xml.Element): Set[String] =
    DialectWalk.elements(xml)(_.isNamed("bibliography"))
      .flatMap(Citation.entryIds(_, isBibliographyEntry))
      .toSet

  private def convertBibliography(element: Xml.Element): Xml.Element =
    if !element.isNamed("bibliography") || BibliographyItem.isList(element) || Citation.isList(element) then
      element
    else if Citation.entryIds(element, isBibliographyEntry).isEmpty then
      Citation.listPlaceholder.setId(element.xmlId)
    else Citation.markList(
      element,
      isBibliographyEntry,
      entry =>
        val withId: Xml.Element = entry.copyXmlId
        withId.getId.filter(_.nonEmpty).fold(withId)(_ => withId.add(BibliographyItem.ItemClass))
    )

  private def isBibliographyEntry(element: Xml.Element): Boolean =
    val name: String = element.getName.qName
    name == "biblioentry" || name == "bibliomixed"

  private def convertCitation(element: Xml.Element): Xml.Element =
    if !element.isNamed("citation") || Citation.isCite(element) then element
    else
      Citation.parseKeyLocator(element.getText) match
        case Some(item) => Citation.cite(Citation.Mode.Parenthetical, Seq(item))
        case None => element

  private def convertCiteLink(element: Xml.Element, biblIds: Set[String]): Xml.Element =
    if !element.isA || Citation.isCite(element) || !element.hasClass("biblioref") then element
    else
      val fragment: Option[String] = element.getHref.flatMap(Link.sameDocumentId)
      if fragment.exists(biblIds.contains) then element
      else
        val key: Option[String] = fragment.filter(Citation.isBibKey)
        val locator: Option[String] = bibliorefLocator(element, fragment)
        key.fold(element)(k => Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item(k, locator))))

  // `@xrefstyle` is a style hint. The locator is `@begin` / `@end` / `@units`, or authored text
  // that is not the empty-link fill (`@xreflabel` or the id).
  private def bibliorefLocator(element: Xml.Element, fragment: Option[String]): Option[String] =
    val begin: Option[String] = element.getNonEmpty("begin")
    val end: Option[String] = element.getNonEmpty("end")
    val units: Option[String] = element.getNonEmpty("units")
    val fromRange: Option[String] = begin.map: start =>
      val span: String = end.fold(start)(stop => s"$start–$stop")
      units.fold(span)(unit => s"$unit $span")
    fromRange.orElse:
      val text: String = element.getText.trim
      val filled: Option[String] =
        element.getNonEmpty("xreflabel").orElse(fragment)
      Option.when(text.nonEmpty && !filled.contains(text))(text)

  private def convertCode(element: Xml.Element): Option[Xml.Nodes] =
    val language: Option[String] =
      element.getNonEmpty("language")
    element.getName.qName match
      case "literal" =>
        Some(Seq(LanguageClass.coded(
          element.renameKeepingClass("code"),
          language,
          LanguageClass.Block.Inline
        )))
      case "code" =>
        Some(Seq(LanguageClass.coded(element, language, LanguageClass.Block.WhenNewline)))
      case "programlisting" | "screen" | "literallayout" =>
        val code: Xml.Element = Xml.element(XmlElement.Code).setChildren(element.getChildren)
        Some(Seq(LanguageClass.coded(code, language, LanguageClass.Block.Always)))
      case _ =>
        None
