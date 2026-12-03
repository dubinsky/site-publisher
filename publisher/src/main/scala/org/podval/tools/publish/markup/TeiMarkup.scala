package org.podval.tools.publish.markup

import org.podval.metadata.Language
import org.podval.tools.publish.site.{PageError, PageErrorReporter}
import org.podval.tools.publish.util.IdGenerator
import org.podval.xml.{Xml, XmlAttribute, XmlElement}
import org.podval.xml.XmlNode.flatMapNodes
import java.io.File
import scala.collection.mutable

/** `@ref` is the raw string. The page graph is not complete while the tree is converted. */
final case class NameMention(ref: String, n: Option[String], form: String)

object TeiMarkup extends Markup(
  name = "TEI",
  xmlWriterConfig = TeiXmlWriterConfig,
  rendersToXml = true,
  extension = XmlMarkup.extension
):
  private[publish] val tei2Html: Xml2Html = Xml2Html("tei")

  override def rootElements: Set[String] =
    Set("TEI", "store", "collection", "entityLists") ++ EntityKind.values.map(_.element).toSet

  def isStoreRoot(element: Xml.Element): Boolean =
    element.isNamed("store") || element.isNamed("collection")

  /** First-parse TEI source checks. `namesWithoutRef` is for documents and store
    * title/abstract/body, not entity-file name elements (those are the definition). */
  private[publish] def reportSourceErrors(
    xml: Xml.Element,
    errorReporter: PageErrorReporter,
    namesWithoutRef: Boolean
  ): Unit =
    if namesWithoutRef then
      DialectWalk.gather(xml)(el =>
        Option.when(
          EntityKind.forNameElement(el.getName.localName).isDefined &&
          el.get("ref").map(_.trim).forall(_.isEmpty)
        )(el.getText)
      ).foreach(text => errorReporter.error(PageError.NoRef, text))
    DialectWalk.gather(xml)(el => Option.when(el.isNamed("unclear"))(unclearMessage(el)))
      .foreach(text => errorReporter.error(PageError.Unclear, text))

  private[publish] def expectedEntityFileName(displayName: String): String =
    displayName.replace(' ', '_')

  override def xmlContent(content: String, sourceFile: File): String = content

  // Sections in TEI:
  //<div type="section" n="2"> // chapter", "section", "part", "subsection", etc
  //  <head>Methodology</head>
  //  <p>...</p>
  //</div>
  override def process(
    xml: Xml.Element,
    errorReporter: PageErrorReporter
  ): Markup.Processed =
    val footnoteCorrelationIds: IdGenerator = IdGenerator("")
    // Title while the root is still `store` / `collection`. The returned title is
    // the renamed tree; the body is emptied of store chrome before the walk.
    val rawTitle: Option[Xml.Element] = documentTitle(xml)
    val title: Option[Xml.Element] = rawTitle.map(convertNames(_, errorReporter))
    val stripped: Xml.Element = rawTitle.fold(xml)(stripTitle(xml, _))
    val body: Xml.Element = DialectWalk.transform(stripped)(convertStoreChrome)
    val headerBiblIds: Set[String] = headerListBiblEntryIds(body)
    val biblIds: Set[String] = listBiblIds(body, headerBiblIds)
    // Header is still on this tree; collection documents drop it later.
    // Endnotes inside it stay notes: the document-header table renders the ones on its cells.
    val hands: Map[String, TeiHand.Hand] = TeiHand.collect(body)
    val reportedHands: mutable.Set[String] = mutable.Set.empty
    val blankPages: Set[String] = Pb.noTranscription(body)
    // One walk: rename this element, finish its children, then build IR.
    // `Emit` inserts the IR nodes without visiting them, so `class` stays `class`.
    val withIr: Xml.Element = body.rewrite(
      (element, parent) =>
        walk(
          element,
          parent,
          inHeader = false,
          footnoteCorrelationIds,
          headerBiblIds,
          biblIds,
          hands,
          reportedHands,
          errorReporter,
          blankPages
        ),
      stopAtCode = false
    )
    Markup.Processed(markHeadedDivs(withIr), title)

  /** One walk of the raw tree. Tracks the open `pb` and records `persName` forms. */
  private[publish] def nameMentions(xml: Xml.Element): Seq[NameMention] =
    val found: mutable.ListBuffer[NameMention] = mutable.ListBuffer.empty
    def walk(element: Xml.Element, n: Option[String], ancestors: List[Xml.Element]): Option[String] =
      // A `pb` without `@n` does not open a page. `missing` and `empty` still do when `@n` is set.
      val opened: Option[String] =
        if element.isNamed("pb") then Pb.from(element).map(_.n).orElse(n)
        else n
      if element.isNamed("persName") then
        val skipped: Boolean = ancestors.exists: el =>
          el.isNamed("editor") && (
            DocumentHeader.editorRole(el, "transcriber") ||
            DocumentHeader.editorRole(el, "translator")
          )
        if !skipped then
          val form: String = PlainText.visible(element, skipNotes = true, skipTips = true)
          element.get("ref").map(_.trim).filter(_.nonEmpty).filter(_ => form.nonEmpty).foreach: ref =>
            found += NameMention(ref, n, form)
      element.childElements.foldLeft(opened): (current, child) =>
        walk(child, current, element :: ancestors)
    val _ = walk(xml, None, Nil)
    found.toSeq

  private def convertNames(element: Xml.Element, errorReporter: PageErrorReporter): Xml.Element =
    DialectWalk.transform(element)(el =>
      copyContentLang(convertSpecial(tei2Html.convert(el), errorReporter))
    )

  private def walk(
    element: Xml.Element,
    parent: Option[Xml.Element],
    inHeader: Boolean,
    footnoteCorrelationIds: IdGenerator,
    headerBiblIds: Set[String],
    biblIds: Set[String],
    hands: Map[String, TeiHand.Hand],
    reportedHands: mutable.Set[String],
    errorReporter: PageErrorReporter,
    blankPages: Set[String]
  ): Xml.Rewrite =
    val converted: Xml.Element = copyContentLang(convertSpecial(tei2Html.convert(element), errorReporter))
    // `teiHeader` endnotes are rendered later, on the document-header cells, not as article footnotes.
    val headerHere: Boolean = inHeader || element.isNamed("teiHeader")
    DialectRewrite.walk(
      converted,
      parent,
      child =>
        walk(
          child,
          Some(converted),
          headerHere,
          footnoteCorrelationIds,
          headerBiblIds,
          biblIds,
          hands,
          reportedHands,
          errorReporter,
          blankPages
        ),
      ready =>
        if headerHere || Footnote.inVerbatim(parent) then None
        else convertFootnote(ready, footnoteCorrelationIds),
      Seq(
        el => convertGlossary(el).getOrElse(el),
        el => convertListBibl(el, headerBiblIds),
        el => convertCite(el, biblIds),
        el => fillEmptyPointer(el, biblIds),
        convertBibliographyPlaceholder,
        convertQuote,
        convertFigure,
        el => convertPb(el, blankPages, errorReporter),
        el => TeiDate.convert(el, errorReporter),
        el => TeiGap.convert(el, errorReporter),
        el => TeiUnclear.convert(el, hands, errorReporter, reportedHands),
        el => TeiHand.convert(el, hands, errorReporter, reportedHands)
      ),
      convertCode,
      AnchorPbSplit.lift
    )

  private def isTeiTitle(element: Xml.Element): Boolean =
    tei2Html.is(element, XmlElement.Title)

  private def documentTitle(root: Xml.Element): Option[Xml.Element] =
    root.getName.qName match
      case "TEI" =>
        pickTitle(
          root.childrenNamed("teiHeader")
            .flatMap(_.childrenNamed("fileDesc"))
            .flatMap(_.childrenNamed("titleStmt"))
            .flatMap(_.childElements.filter(isTeiTitle))
        )
      case "store" | "collection" | "entityLists" =>
        pickTitle(root.childElements.filter(isTeiTitle))
      case "div" if root.hasClass("store") || root.hasClass("collection") =>
        pickTitle(root.childElements.filter(isTeiTitle))
      case _ =>
        None

  private def pickTitle(candidates: Seq[Xml.Element]): Option[Xml.Element] =
    val nonempty: Seq[Xml.Element] = candidates.filter(_.getText.trim.nonEmpty)
    nonempty.find(_.get(XmlAttribute.Type).contains("main")).orElse(nonempty.headOption)

  private def stripTitle(root: Xml.Element, title: Xml.Element): Xml.Element =
    root.setChildren(root.getChildren.flatMapNodes: node =>
      if node eq title then Seq.empty
      else node.asElement.match
        case Some(el) => Seq(stripTitle(el, title))
        case None => Seq(node)
    )

  // Transform is parent-first, so this is a second pass after convert.
  private[markup] def markHeadedDivs(xml: Xml.Element): Xml.Element =
    DialectWalk.transform(xml): element =>
      Section.markHeaded(element, tei2Html.is(_, XmlElement.Head))

  private def convertSpecial(element: Xml.Element, errorReporter: PageErrorReporter): Xml.Element =
    val stripped: Xml.Element = dropIncludes(element)
    stripped.getName.qName match
      case "row" =>
        stripped.renameKeepingClass("tr")

      case "cell" =>
        copyRows(stripped.copyAttribute("cols", "colspan")).renameKeepingClass("td")

      case "graphic" =>
        stripped.copyAttribute("url", "src").renameKeepingClass("img")

      case "ref" | "ptr" =>
        teiHref(stripped).fold(stripped.renameKeepingClass("a"))(value =>
          stripped.setHref(value).renameKeepingClass("a")
        )

      case "term" =>
        teiHref(stripped).fold(stripped)(value => stripped.setHref(value).renameKeepingClass("a"))

      case name if isEntityName(name) =>
        val ref: Option[String] = stripped.get("ref").map(_.trim).filter(_.nonEmpty)
        ref.fold(stripped)(_ => stripped.copyAttribute("ref", "href").renameKeepingClass("a"))

      case name if isEntityList(name) =>
        convertEntityList(stripped)

      case _ =>
        stripped

  /** Xml2Html + TEI specials for a store header fragment (`title`, `abstract`).
    * Date, gap, unclear, and hand tips are a second walk: the first re-enters the tip span and would
    * rename `class` to `tei-class`. */
  private[publish] def convertFragment(xml: Xml.Element, errorReporter: PageErrorReporter): Xml.Element =
    val hands: Map[String, TeiHand.Hand] = TeiHand.collect(xml)
    val reportedHands: mutable.Set[String] = mutable.Set.empty
    val converted: Xml.Element = DialectWalk.transform(xml): element =>
      copyContentLang(convertSpecial(tei2Html.convert(element), errorReporter))
    DialectWalk.transform(converted): element =>
      val dated: Xml.Element = TeiDate.convert(element, errorReporter)
      val gapped: Xml.Element = TeiGap.convert(dated, errorReporter)
      val unclear: Xml.Element = TeiUnclear.convert(gapped, hands, errorReporter, reportedHands)
      TeiHand.convert(unclear, hands, errorReporter, reportedHands)

  /** Convert `note place="end"` and `place="foot"` in an already-assembled fragment tree
    * (one id sequence), then harvest, number, and append the lists. */
  private[publish] def finishFootnotes(xml: Xml.Element, report: PageErrorReporter): Xml.Element =
    val footnoteCorrelationIds: IdGenerator = IdGenerator("")
    val converted: Xml.Element = DialectWalk.rewrite(xml): (element, parent) =>
      if Footnote.inVerbatim(parent) then Xml.Rewrite.Keep(element)
      else convertFootnote(element, footnoteCorrelationIds) match
        case Some(nodes) => Xml.Rewrite.Replace(nodes)
        case None => Xml.Rewrite.Keep(element)
    Footnote.finish(converted, report, localTables = false)

  private def convertStoreChrome(element: Xml.Element): Xml.Element = element.getName.localName match
    case "store" | "collection" => element.setChildren(Seq.empty)
    case _ => element

  private def copyRows(element: Xml.Element): Xml.Element =
    element.get("rows").map(_.trim).flatMap(_.toIntOption) match
      case Some(n) if n > 1 => element.set("rowspan", n.toString)
      case _ => element

  /** Page-error text for one `unclear`. Cert is the source token, not the lowercased CSS value. */
  private def unclearMessage(element: Xml.Element): String =
    val reading: String = element.getText
    val cert: Option[String] = element.get("cert").map(_.trim).filter(_.nonEmpty)
    val reason: Option[String] = element.get("reason").map(_.trim).filter(_.nonEmpty)
    (cert, reason) match
      case (None, None) => reading
      case (Some(certainty), None) => s"$reading (cert: $certainty)"
      case (None, Some(why)) => s"$reading (reason: $why)"
      case (Some(certainty), Some(why)) => s"$reading (cert: $certainty; reason: $why)"

  private def dropIncludes(element: Xml.Element): Xml.Element =
    element.setChildren(element.getChildren.filterNot(node => node.asElement.exists(_.isInclude)))

  private def teiHref(element: Xml.Element): Option[String] =
    element.getHref
      .orElse(element.get("ref"))
      .orElse(tei2Html.get(element, XmlAttribute.Target))

  // After Xml2Html. Only `xml:lang` becomes HTML `lang`. Bare `lang` is already `tei-lang`.
  private def copyContentLang(element: Xml.Element): Xml.Element =
    element.get(XmlAttribute.XmlLang).map(_.trim).filter(_.nonEmpty).fold(element): code =>
      element.set(XmlAttribute.Lang, code)

  // After Xml2Html so `a.pb` / icon `class` is not prefixed to `tei-class`.
  // `TeiGap.convert` is in this pass for the same reason (`span.gap-tip`).
  private def convertPb(
    element: Xml.Element,
    blankPages: Set[String],
    errorReporter: PageErrorReporter
  ): Xml.Element =
    if !element.isNamed("pb") then element
    else
      given Language.Spec = errorReporter.languageSpec
      val chrome: Option[(String, String)] = errorReporter.interfaceChrome
      Pb.from(element) match
        case Some(pb) =>
          val n: Option[String] = Some(pb.n)
          if pb.isMissing then Pb.missingLine(n, empty = pb.isEmpty, chrome = chrome)
          else Pb.anchor(n, blank = blankPages.contains(pb.n), chrome = chrome)
        // `@n` is required on `Pb`. A break without it still renders; missing and empty are not on that value.
        case None =>
          if Pb.truth(element.get("missing")) then
            Pb.missingLine(None, empty = Pb.truth(element.get("empty")), chrome = chrome)
          else Pb.anchor(None, chrome = chrome)

  // Figure in TEI: <figure> with <graphic url> (already <img>) and optional <head>/<figDesc>.
  // Convert after Xml2Html so Figure IR classes are not prefixed to tei-class.
  private def convertFigure(element: Xml.Element): Xml.Element =
    if !element.isElement(XmlElement.Figure) || Figure.is(element) then element
    else
      val children: Xml.Nodes = element.getChildren.filterNot(_.isWhitespace)
      val heads: Xml.Nodes = children.filter(isTeiCaption)
      val descs: Xml.Nodes = children.filter(isFigDesc)
      val captionSource: Xml.Nodes = if heads.nonEmpty then heads else descs
      val body: Xml.Nodes =
        children.filterNot: node =>
          heads.exists(_ eq node) || (heads.isEmpty && descs.exists(_ eq node))
      val caption: Xml.Nodes = captionSource.flatMap: node =>
        node.asElement.fold(Seq(node))(_.getChildren.filterNot(_.isWhitespace).toSeq)
      Figure.make(caption, body).setId(element.xmlId)

  private def isTeiCaption(node: Xml.Node): Boolean =
    node.asElement.exists(tei2Html.is(_, XmlElement.Head))

  private def isFigDesc(node: Xml.Node): Boolean =
    node.asElement.exists(el => el.getName.qName.equalsIgnoreCase("figDesc"))

  // Quote in TEI: <quote>, or <cit> grouping quote/q with bibl/biblStruct/ref.
  // Convert after Xml2Html so Quote IR classes are not prefixed to tei-class.
  // Bare <q> stays HTML <q> (inline). Do not invent attribution from @who/@source.
  private def convertQuote(element: Xml.Element): Xml.Element = element.getName.qName match
    case "cit" => convertCit(element)
    case "quote" => convertBareQuote(element)
    case _ => element

  private def convertCit(element: Xml.Element): Xml.Element =
    val children: Xml.Nodes = element.getChildren.filterNot(_.isWhitespace)
    val quoted: Xml.Nodes = children.filter(isQuoted)
    // cit without a quote is a bibliographic pointer, not a block quotation.
    if quoted.isEmpty then element else
      val body: Xml.Nodes = quoted.flatMap(unwrapQuoted)
      val attribution: Xml.Nodes = children.filter(isCitAttribution).flatMap(asAttribution)
      val id: Option[String] =
        element.xmlId.orElse(quoted.flatMap(_.asElement).find(el => el.xmlId.isDefined).flatMap(_.xmlId))
      Quote.make(None, attribution, body).setId(id)

  // listBibl in teiHeader / fileDesc is catalogue metadata, not the document bibliography.
  // Identity of the list element is not stable across transform copies; skip by entry xml:id.
  private def headerListBiblEntryIds(xml: Xml.Element): Set[String] =
    DialectWalk.elements(xml)(_.isNamed("teiHeader"))
      .flatMap(header => DialectWalk.elements(header)(_.isNamed("listBibl")))
      .flatMap(entryIds)
      .toSet

  private def entryIds(list: Xml.Element): Seq[String] = list
    .childElements
    .filter(isBibliographyEntry)
    .flatMap(_.xmlId)

  private def listBiblIds(xml: Xml.Element, headerBiblIds: Set[String]): Set[String] =
    DialectWalk.elements(xml)(_.isNamed("listBibl"))
    .flatMap(entryIds)
    .filterNot(headerBiblIds.contains)
    .toSet

  private def convertListBibl(element: Xml.Element, headerBiblIds: Set[String]): Xml.Element =
    if !element.isNamed("listBibl") || BibliographyItem.isList(element) then element
    else if entryIds(element).exists(headerBiblIds.contains) then element
    else
      val children: Xml.Nodes = element.getChildren.map: node =>
        node.asElement.filter(isBibliographyEntry) match
          case Some(entry) =>
            val withId: Xml.Element = entry.xmlId.fold(entry)(entry.setId)
            withId.add(BibliographyItem.ItemClass)
          case None =>
            node
      element.add(Citation.ListClass).setChildren(children)

  private def isBibliographyEntry(element: Xml.Element): Boolean =
    val name: String = element.getName.qName
    name == "bibl" || name == "biblStruct" || name == "biblFull"

  private def fillEmptyPointer(element: Xml.Element, biblIds: Set[String]): Xml.Element =
    if !element.isA || biblIds.isEmpty then element else
      val fragment: Option[String] = element.getHref.filter(_.startsWith("#")).map(_.substring(1))
      val empty: Boolean = element.getChildren.filterNot(_.isWhitespace).isEmpty
      fragment.filter(biblIds.contains).filter(_ => empty) match
        case Some(id) =>
          val label: String = element.get("n").map(_.trim).filter(_.nonEmpty).getOrElse(id)
          element.setText(label)
        case None =>
          element

  private def isEntityName(name: String): Boolean =
    EntityKind.values.exists(_.nameElement == name)

  private def isEntityList(name: String): Boolean =
    EntityKind.values.exists(_.listElement == name)

  private def convertEntityList(element: Xml.Element): Xml.Element =
    val withId: Xml.Element =
      element.get("n").map(_.trim).filter(_.nonEmpty).fold(element)(element.setId)
    withId.setChildren(withId.getChildren.map: node =>
      node.asElement match
        case Some(el) if isTeiTitle(el) => el.rename(tei2Html.elementName(XmlElement.Head))
        case _ => node
    )

  private def isEntityNameLink(element: Xml.Element): Boolean =
    EntityKind.values.exists(kind => element.hasClass(kind.nameElement))

  // Front-matter `.bib` keys: `@cRef`, or a bare `@target` that is not a native listBibl id.
  // `#id` to a listBibl entry stays an internal link (tips). Same key can be used both ways
  // (`#knuth79` vs citeproc `#bibl-knuth79`).
  // Entity `@ref` on persName/placeName/orgName is a filename, not a bib key.
  private def convertCite(element: Xml.Element, biblIds: Set[String]): Xml.Element =
    if !element.isA || Citation.isCite(element) || isEntityNameLink(element) then element else
      val href: Option[String] = element.getHref.map(_.trim).filter(_.nonEmpty)
      val fragment: Option[String] =
        href.filter(_.startsWith("#")).map(_.substring(1)).filter(_.nonEmpty)
      if fragment.exists(biblIds.contains) then element
      else if href.exists(biblIds.contains) then
        element.setHref(s"#${href.get}")
      else
        val fromCref: Option[String] =
          element.get("cRef").orElse(element.get("cref")).map(_.trim).filter(Citation.isBibKey)
        val fromBare: Option[String] =
          href.filter(h => !h.startsWith("#") && !h.contains("/") && Citation.isBibKey(h))
        val key: Option[String] = fromCref.orElse(fromBare)
        val locator: Option[String] = element.get("n").map(_.trim).filter(_.nonEmpty)
        key.fold(element)(k =>
          Citation.cite(Citation.Mode.Parenthetical, Seq(Citation.Item(k, locator)))
        )

  // Empty `div type="bibliography"` (or reserved `class="bibliography"`) is the citeproc placeholder.
  private def convertBibliographyPlaceholder(element: Xml.Element): Xml.Element =
    if Citation.isList(element) || !element.getName.qName.equalsIgnoreCase("div") then element
    else if !isTeiBibliographyPlaceholder(element) then element
    else Citation.listPlaceholder.setId(element.xmlId)

  private def isTeiBibliographyPlaceholder(element: Xml.Element): Boolean =
    val empty: Boolean = element.getChildren.forall(_.isWhitespace)
    val typed: Boolean = element.get(XmlAttribute.Type).contains("bibliography")
    val classed: Boolean =
      tei2Html.get(element, XmlAttribute.CssClass).exists(_.split(" ").exists(_ == "bibliography"))
    empty && (typed || classed)

  private def convertBareQuote(element: Xml.Element): Xml.Element =
    val children: Xml.Nodes = element.getChildren.filterNot(_.isWhitespace)
    val (bibl: Xml.Nodes, body: Xml.Nodes) = children.partition(isBibl)
    Quote.make(None, bibl.flatMap(asAttribution), body).setId(element.xmlId)

  private def isQuoted(node: Xml.Node): Boolean =
    node.asElement.exists(el => el.isNamed("quote") || el.isNamed("q") || Quote.is(el))

  private def isBibl(node: Xml.Node): Boolean =
    node.asElement.exists(el =>
      el.isNamed("bibl") || el.isNamed("biblStruct") || el.isNamed("listBibl")
    )

  private def isCitAttribution(node: Xml.Node): Boolean =
    isBibl(node) || node.asElement.exists(el =>
      el.isNamed("ref") || el.isNamed("ptr") || el.isA
    )

  private def unwrapQuoted(node: Xml.Node): Xml.Nodes = node
    .asElement
    .filter(el => el.isNamed("quote") || el.isNamed("q") || Quote.is(el))
    .fold(Seq(node))(_.getChildren.filterNot(_.isWhitespace))

  private def asAttribution(node: Xml.Node): Xml.Nodes =
    node.asElement.filter(el => el.isNamed("bibl") || el.isNamed("biblStruct")) match
      case Some(el) =>
        Seq(Xml.element("cite").setChildren(el.getChildren.filterNot(_.isWhitespace)))
      case None =>
        Seq(node)

  // Glossary in TEI: <list type="gloss"> (also type="glossary") of <label>/<item>.
  // Convert after Xml2Html so Glossary IR classes are not prefixed to tei-class.
  private def convertGlossary(element: Xml.Element): Option[Xml.Element] =
    val isGlossList: Boolean =
      element.isNamed("list") &&
      element.get(XmlAttribute.Type).exists(t => t == "gloss" || t == "glossary")
    if !isGlossList then None else Some:
      element.renameKeepingClass("dl")
        .setChildren(groupGlossEntries(element.getChildren))
        .add(Glossary.ListClass)

  private def groupGlossEntries(nodes: Xml.Nodes): Xml.Nodes =
    var result: Xml.Nodes = Nil
    var pendingLabel: Option[Xml.Element] = None

    def asDt(label: Xml.Element): Xml.Element =
      Xml.element(XmlElement.Dt).setChildren(label.getChildren.filterNot(_.isWhitespace))

    def asDd(item: Xml.Element): Xml.Element =
      Xml.element(XmlElement.Dd).setChildren(item.getChildren.filterNot(_.isWhitespace))

    def emit(label: Xml.Element, item: Option[Xml.Element]): Unit =
      val dt: Xml.Element = asDt(label)
      val dd: Option[Xml.Element] = item.map(asDd)
      val id: Option[String] =
        label.xmlId.orElse(item.flatMap(_.xmlId)).orElse:
          val text: String = dt.getText.trim
          Option.when(text.nonEmpty)(IdGenerator.toId(text))
      result = result :+ Glossary.item(id, dt +: dd.toSeq)

    nodes.foreach: node =>
      node.asElement match
        case Some(label) if label.isNamed("label") =>
          pendingLabel.foreach(emit(_, None))
          pendingLabel = Some(label)
        case Some(item) if item.isNamed("item") =>
          pendingLabel match
            case Some(label) =>
              emit(label, Some(item))
              pendingLabel = None
            case None =>
              result = result :+ node
        case Some(_) =>
          pendingLabel.foreach(emit(_, None))
          pendingLabel = None
          result = result :+ node
        case None =>
          if !node.isWhitespace then
            pendingLabel.foreach(emit(_, None))
            pendingLabel = None
            result = result :+ node

    pendingLabel.foreach(emit(_, None))
    result

  // Code in TEI: <code lang="scala"> (tagdocs). `code` is not reserved; @lang is.
  // Inline stays <code class="language-…">; a newline means a block, wrapped in <pre>.
  // Do not convert <eg> / <egXML>.
  private def convertCode(element: Xml.Element): Option[Xml.Nodes] =
    if !element.isNamed("code") then None
    else
      val lang: Option[String] =
        tei2Html.get(element, XmlAttribute.Lang).map(_.trim).filter(_.nonEmpty)
      var code: Xml.Element = element
      lang.foreach: name =>
        val cls: String = s"language-${name.toLowerCase}"
        if !code.hasClass(cls) then code = code.addClass(cls)
      val wrapped: Xml.Element =
        if code.getText.contains('\n') then Xml.element(XmlElement.Pre).setChildren(Seq(code))
        else code
      Some(Seq(wrapped))

  // Footnotes in TEI:
  // <note place="end" n="3">Encoder endnote</note>
  // <note place="foot">Source footnote</note>
  // `@n` is only the visible marker. Series order and fragment ids ignore it.
  // The two places are separate series.
  private def convertFootnote(element: Xml.Element, correlationIds: IdGenerator): Option[Xml.Nodes] =
    val series: Option[FootnoteSeries] =
      if !element.isNamed("note") then None
      else element.get("place") match
        case Some("end") => Some(FootnoteSeries.End)
        case Some("foot") => Some(FootnoteSeries.Foot)
        case _ => None
    series.map: which =>
      val correlationId: String = correlationIds.generate()
      val marker: Option[String] = element.get("n")
      // `copyContentLang` has already turned `xml:lang` into HTML `lang`. The `note` element is dropped.
      val contentLang: Option[String] = element.get(XmlAttribute.Lang).map(_.trim).filter(_.nonEmpty)
      Seq(
        Footnote.link(correlationId, marker, which),
        Footnote.body(correlationId, element.getChildren, marker, which, contentLang)
      )
