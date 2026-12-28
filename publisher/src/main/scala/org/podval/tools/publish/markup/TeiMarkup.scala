package org.podval.tools.publish.markup

import org.podval.metadata.Language
import org.podval.tools.publish.util.IdGenerator
import org.podval.xml.{Xml, XmlAttribute, XmlElement}
import org.podval.xml.XmlNode.flatMapNodes
import java.io.File
import scala.collection.mutable

object TeiMarkup extends Markup(
  name = "TEI",
  xmlWriterConfig = TeiXmlWriterConfig,
  rendersToXml = true,
  extension = XmlMarkup.extension
):
  private[publish] val tei2Html: Xml2Html = Xml2Html("tei")

  override def rootElements: Set[String] =
    XmlRoot.teiLocalNames ++ EntityKind.values.map(_.element).toSet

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
          el.getNonEmpty("ref").isEmpty
        )(el.getText)
      ).foreach(text => errorReporter.error(PageErrorKind.NoRef, text))
    DialectWalk.gather(xml)(el => Option.when(el.isNamed("unclear"))(unclearMessage(el)))
      .foreach(text => errorReporter.error(PageErrorKind.Unclear, text))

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
    val tipIds: IdGenerator = IdGenerator("_tip")
    DialectConvert.process(
      xml,
      documentTitle,
      title => convertNames(title, errorReporter),
      stripTitle,
      stripped => DialectWalk.transform(stripped)(convertStoreChrome),
      body =>
        val headerBiblIds: Set[String] = headerListBiblEntryIds(body)
        val biblIds: Set[String] = listBiblIds(body, headerBiblIds)
        val hands: Map[String, TeiHand.Hand] = TeiHand.collect(body)
        val reportedHands: mutable.Set[String] = mutable.Set.empty
        val blankPages: Set[String] = Pb.noTranscription(body)
        body.rewrite(
          (element, parent) =>
            walk(
              element,
              parent,
              inHeader = false,
              footnoteCorrelationIds,
              tipIds,
              headerBiblIds,
              biblIds,
              hands,
              reportedHands,
              errorReporter,
              blankPages
            ),
          stopAtCode = false
        ),
      markHeadedDivs
    )

  private def convertNames(element: Xml.Element, errorReporter: PageErrorReporter): Xml.Element =
    DialectWalk.transform(element)(el =>
      copyContentLang(convertSpecial(tei2Html.convert(el), errorReporter))
    )

  private def walk(
    element: Xml.Element,
    parent: Option[Xml.Element],
    inHeader: Boolean,
    footnoteCorrelationIds: IdGenerator,
    tipIds: IdGenerator,
    headerBiblIds: Set[String],
    biblIds: Set[String],
    hands: Map[String, TeiHand.Hand],
    reportedHands: mutable.Set[String],
    errorReporter: PageErrorReporter,
    blankPages: Set[String]
  ): Xml.Rewrite =
    val inLabelRow: Boolean = parent.exists(p => p.isElement(XmlElement.Tr) && isLabelRole(p))
    val converted: Xml.Element = copyContentLang(convertSpecial(tei2Html.convert(element), errorReporter, inLabelRow))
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
          tipIds,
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
        el => convertDateGapUnclearHand(el, hands, errorReporter, reportedHands, tipIds)
      ),
      convertCode,
      AnchorPbSplit.lift
    )

  private def isTeiTitle(element: Xml.Element): Boolean =
    tei2Html.is(element, XmlElement.Title)

  private def documentTitle(root: Xml.Element): Option[Xml.Element] =
    XmlRoot.of(root.getName.localName) match
      case Some(XmlRoot.Tei) =>
        pickTitle(
          root.childrenNamed("teiHeader")
            .flatMap(_.childrenNamed("fileDesc"))
            .flatMap(_.childrenNamed("titleStmt"))
            .flatMap(_.childElements.filter(isTeiTitle))
        )
      case Some(XmlRoot.Store) | Some(XmlRoot.EntityList) =>
        pickTitle(root.childElements.filter(isTeiTitle))
      case Some(XmlRoot.Entity(_)) =>
        None
      case Some(XmlRoot.DocBook) =>
        None
      case None if root.getName.qName == "div" && (root.hasClass("store") || root.hasClass("collection")) =>
        pickTitle(root.childElements.filter(isTeiTitle))
      case None =>
        None

  private def pickTitle(candidates: Seq[Xml.Element]): Option[Xml.Element] =
    StoreIndex.selectTitle(candidates)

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

  private def isLabelRole(element: Xml.Element): Boolean =
    element.get(XmlAttribute.Role).exists(_.trim.equalsIgnoreCase("label"))

  private def convertSpecial(
    element: Xml.Element,
    errorReporter: PageErrorReporter,
    inLabelRow: Boolean = false
  ): Xml.Element =
    element.getName.qName match
      case "row" =>
        element.renameKeepingClass("tr")

      case "cell" =>
        val withSpans: Xml.Element = copyRows(element.copyAttribute("cols", "colspan"), errorReporter)
        val isLabel: Boolean = inLabelRow || isLabelRole(element)
        if !isLabel then withSpans.renameKeepingClass("td")
        else
          val scope: String = if inLabelRow then "col" else "row"
          val withScope: Xml.Element =
            if withSpans.get("scope").isDefined then withSpans else withSpans.set("scope", scope)
          withScope.renameKeepingClass("th")

      case "graphic" =>
        val (descText: Option[String], children: Xml.Nodes) = extractGraphicDesc(element.getChildren)
        val withSrc: Xml.Element = element.setChildren(children).copyAttribute("url", "src")
        val withAlt: Xml.Element =
          if withSrc.get(XmlAttribute.Alt).isDefined then withSrc
          else withSrc.set(XmlAttribute.Alt, descText.getOrElse(""))
        withAlt.renameKeepingClass("img")

      case "ref" | "ptr" =>
        teiHref(element).fold(element.renameKeepingClass("a"))(value =>
          element.setHref(value).renameKeepingClass("a")
        )

      case "term" =>
        teiHref(element).fold(element)(value => element.setHref(value).renameKeepingClass("a"))

      case name if isEntityName(name) =>
        val ref: Option[String] = element.getNonEmpty("ref")
        ref.fold(element)(_ => element.copyAttribute("ref", "href").renameKeepingClass("a"))

      case name if isEntityList(name) =>
        convertEntityList(element)

      case _ =>
        element

  /** Xml2Html + TEI specials for a store header fragment (`title`, `abstract`).
    * Date, gap, unclear, and hand tips are a second walk: the first re-enters the tip span and would
    * rename `class` to `tei-class`. */
  private[publish] def convertFragment(
    xml: Xml.Element,
    errorReporter: PageErrorReporter,
    tipIds: IdGenerator = IdGenerator("_frag_tip")
  ): Xml.Element =
    val hands: Map[String, TeiHand.Hand] = TeiHand.collect(xml)
    val reportedHands: mutable.Set[String] = mutable.Set.empty
    val converted: Xml.Element = DialectWalk.transform(xml): element =>
      copyContentLang(convertSpecial(tei2Html.convert(element), errorReporter))
    DialectWalk.transform(converted): element =>
      convertDateGapUnclearHand(element, hands, errorReporter, reportedHands, tipIds)

  private def convertDateGapUnclearHand(
    element: Xml.Element,
    hands: Map[String, TeiHand.Hand],
    errorReporter: PageErrorReporter,
    reportedHands: mutable.Set[String],
    tipIds: IdGenerator
  ): Xml.Element =
    TeiHand.convert(
      TeiUnclear.convert(
        TeiGap.convert(
          TeiDate.convert(element, errorReporter, Some(tipIds)),
          errorReporter,
          Some(tipIds)
        ),
        hands, errorReporter, reportedHands, Some(tipIds)
      ),
      hands, errorReporter, reportedHands, Some(tipIds)
    )

  /** Convert `note place="end"`, `place="foot"`, and `place="bottom"` in an already-assembled fragment tree
    * (one id sequence), then harvest, number, and append the lists. `place="bottom"` is the source series. */
  private[publish] def finishFootnotes(
    xml: Xml.Element,
    report: PageErrorReporter,
    idPrefix: String = ""
  ): Xml.Element =
    val footnoteCorrelationIds: IdGenerator = IdGenerator("")
    val converted: Xml.Element = DialectWalk.rewrite(xml): (element, parent) =>
      if Footnote.inVerbatim(parent) then Xml.Rewrite.Keep(element)
      else convertFootnote(element, footnoteCorrelationIds) match
        case Some(nodes) => Xml.Rewrite.Replace(nodes)
        case None => Xml.Rewrite.Keep(element)
    Footnote.finish(converted, report, localTables = false, idPrefix = idPrefix)

  private def convertStoreChrome(element: Xml.Element): Xml.Element =
    XmlRoot.of(element.getName.localName) match
      case Some(XmlRoot.Store) => element.setChildren(Seq.empty)
      case Some(XmlRoot.Tei) => element
      case Some(XmlRoot.EntityList) => element
      case Some(XmlRoot.Entity(_)) => element
      case Some(XmlRoot.DocBook) => element
      case None => element

  private def copyRows(element: Xml.Element, errorReporter: PageErrorReporter): Xml.Element =
    element.getNonEmpty("rows") match
      case None => element
      case Some(raw) =>
        raw.toIntOption match
          case Some(n) if n > 1 => element.set("rowspan", n.toString)
          case Some(n) if n == 1 => element
          case _ =>
            errorReporter.error(PageErrorKind.InvalidAttribute, s"invalid @rows '$raw'")
            element

  /** Page-error text for one `unclear`. Cert is the source token, not the lowercased CSS value. */
  private def unclearMessage(element: Xml.Element): String =
    val reading: String = element.getText
    val cert: Option[String] = element.getNonEmpty("cert")
    val reason: Option[String] = element.getNonEmpty("reason")
    (cert, reason) match
      case (None, None) => reading
      case (Some(certainty), None) => s"$reading (cert: $certainty)"
      case (None, Some(why)) => s"$reading (reason: $why)"
      case (Some(certainty), Some(why)) => s"$reading (cert: $certainty; reason: $why)"

  private def teiHref(element: Xml.Element): Option[String] =
    element.getHref
      .orElse(element.get("ref"))
      .orElse(tei2Html.get(element, XmlAttribute.Target))

  // After Xml2Html. Only `xml:lang` becomes HTML `lang`. Bare `lang` is already `tei-lang`.
  // `dir` follows `LanguageCode.direction` of that authored token, so CSS can key off `[dir]`.
  private def copyContentLang(element: Xml.Element): Xml.Element =
    element.getNonEmpty(XmlAttribute.XmlLang).fold(element): token =>
      LanguageCode.parse(Some(token)).fold(element.set(XmlAttribute.Lang, token)): code =>
        element.set(XmlAttribute.Lang, token).set("dir", code.direction)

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
      val pageType: PageType = errorReporter.pageType
      val pb: Pb = Pb.from(element).get
      if pb.isMissing then
        Pb.missingLine(pb.n, empty = pb.isEmpty, chrome = chrome, pageType = pageType)
      else
        Pb.anchor(
          pb.n,
          blank = pb.n.exists(blankPages.contains),
          chrome = chrome,
          pageType = pageType
        )

  private def extractGraphicDesc(nodes: Xml.Nodes): (Option[String], Xml.Nodes) =
    val (descs, rest) = nodes.partition(node => node.asElement.exists(_.isNamed("desc")))
    val text: String = descs.map(_.getText).mkString(" ").replaceAll("\\s+", " ").trim
    (Option.when(text.nonEmpty)(text), rest)

  // Figure in TEI: <figure> with <graphic url> (already <img>) and optional <head>/<figDesc>.
  // Convert after Xml2Html so Figure IR classes are not prefixed to tei-class.
  private def convertFigure(element: Xml.Element): Xml.Element =
    Figure.convert(element, _.isElement(XmlElement.Figure)): element =>
      val children: Xml.Nodes = element.getChildren.filterNot(_.isWhitespace)
      val heads: Xml.Nodes = children.filter(isTeiCaption)
      val descs: Xml.Nodes = children.filter(isFigDesc)
      val figDescAlt: Option[String] =
        if heads.isEmpty then None
        else
          val text: String = descs.map(_.getText).mkString(" ").replaceAll("\\s+", " ").trim
          Option.when(text.nonEmpty)(text)
      val built: Xml.Element = Figure.fromCaptions(element, _ => if heads.nonEmpty then heads else descs)
      figDescAlt match
        case None => built
        case Some(alt) => applyFallbackImgAlt(built, alt)

  private def applyFallbackImgAlt(figure: Xml.Element, alt: String): Xml.Element =
    var used: Boolean = false
    def rewrite(el: Xml.Element): Xml.Element =
      el.setChildren(el.getChildren.map: node =>
        node.asElement match
          case Some(img) if img.isElement(XmlElement.Img) && img.getNonEmpty(XmlAttribute.Alt).isEmpty =>
            used = true
            img.set(XmlAttribute.Alt, alt)
          case Some(child) => rewrite(child)
          case None => node
      )
    val updated: Xml.Element = rewrite(figure)
    if !used then figure
    else updated.setChildren(updated.getChildren.filterNot(isFigDesc))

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
    Quote.convert(element, _.isNamed("cit")): element =>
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
      .flatMap(Citation.entryIds(_, isBibliographyEntry))
      .toSet

  private def listBiblIds(xml: Xml.Element, headerBiblIds: Set[String]): Set[String] =
    DialectWalk.elements(xml)(_.isNamed("listBibl"))
      .flatMap(Citation.entryIds(_, isBibliographyEntry))
      .filterNot(headerBiblIds.contains)
      .toSet

  private def convertListBibl(element: Xml.Element, headerBiblIds: Set[String]): Xml.Element =
    if !element.isNamed("listBibl") || BibliographyItem.isList(element) then element
    else if Citation.entryIds(element, isBibliographyEntry).exists(headerBiblIds.contains) then element
    else Citation.markList(element, isBibliographyEntry, entry =>
      entry.xmlId.fold(entry)(entry.setId).add(BibliographyItem.ItemClass)
    )

  private def isBibliographyEntry(element: Xml.Element): Boolean =
    val name: String = element.getName.qName
    name == "bibl" || name == "biblStruct" || name == "biblFull"

  private def fillEmptyPointer(element: Xml.Element, biblIds: Set[String]): Xml.Element =
    if !element.isA || biblIds.isEmpty then element else
      val fragment: Option[String] = element.getHref.flatMap(Link.sameDocumentId)
      val empty: Boolean = element.getChildren.filterNot(_.isWhitespace).isEmpty
      fragment.filter(biblIds.contains).filter(_ => empty) match
        case Some(id) =>
          val label: String = element.getNonEmpty("n").getOrElse(id)
          element.setText(label)
        case None =>
          element

  private def isEntityName(name: String): Boolean =
    EntityKind.forNameElement(name).isDefined

  private def isEntityList(name: String): Boolean =
    EntityKind.forListElement(name).isDefined

  private def convertEntityList(element: Xml.Element): Xml.Element =
    val withId: Xml.Element =
      element.getNonEmpty("n").fold(element)(element.setId)
    withId.setChildren(withId.getChildren.map: node =>
      node.asElement match
        case Some(el) if isTeiTitle(el) => el.rename(tei2Html.elementName(XmlElement.Head))
        case _ => node
    )

  private def isEntityNameLink(element: Xml.Element): Boolean =
    EntityKind.forClass(element).isDefined

  // Front-matter `.bib` keys: `@cRef`, or a bare `@target` that is not a native listBibl id.
  // `#id` to a listBibl entry stays an internal link (tips). Same key can be used both ways
  // (`#knuth79` vs citeproc `#bibl-knuth79`).
  // Entity `@ref` on persName/placeName/orgName is a filename, not a bib key.
  private def convertCite(element: Xml.Element, biblIds: Set[String]): Xml.Element =
    if !element.isA || Citation.isCite(element) || isEntityNameLink(element) then element else
      val href: Option[String] = element.getNonEmpty(XmlAttribute.Href)
      val fragment: Option[String] = href.flatMap(Link.sameDocumentId)
      if fragment.exists(biblIds.contains) then element
      else if href.exists(biblIds.contains) then
        element.setHref(s"#${href.get}")
      else
        val fromCref: Option[String] =
          element.get("cRef").orElse(element.get("cref")).map(_.trim).filter(Citation.isBibKey)
        val fromBare: Option[String] =
          href.filter(h => !h.startsWith("#") && !h.contains("/") && Citation.isBibKey(h))
        val key: Option[String] = fromCref.orElse(fromBare)
        val locator: Option[String] = element.getNonEmpty("n")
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
    Quote.convert(element, _.isNamed("quote")): element =>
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

    def emit(label: Xml.Element, item: Option[Xml.Element]): Unit =
      result = result :+ Glossary.entry(
        label.xmlId.orElse(item.flatMap(_.xmlId)),
        label.getChildren.filterNot(_.isWhitespace),
        item.map(_.getChildren.filterNot(_.isWhitespace))
      )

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
      Some(Seq(LanguageClass.coded(element, lang, LanguageClass.Block.WhenNewline)))

  // Footnotes in TEI:
  // <note place="end" n="3">Encoder endnote</note>
  // <note place="foot">Source footnote</note>
  // <note place="bottom">Source footnote at the foot of the page</note>
  // `@n` is only the visible marker. Series order and fragment ids ignore it.
  // `end` is the encoder series. `foot` and `bottom` are the source series.
  // `place="margin"` and an unplaced `note` stay inline.
  private def convertFootnote(element: Xml.Element, correlationIds: IdGenerator): Option[Xml.Nodes] =
    val series: Option[FootnoteSeries] =
      if !element.isNamed("note") then None
      else element.get("place").map(_.trim) match
        case Some("end") => Some(FootnoteSeries.End)
        case Some("foot") | Some("bottom") => Some(FootnoteSeries.Foot)
        case _ => None
    series.map: which =>
      val correlationId: String = correlationIds.generate()
      val marker: Option[String] = element.get("n")
      // `copyContentLang` has already turned `xml:lang` into HTML `lang`. The `note` element is dropped.
      val contentLang: Option[LanguageCode] = LanguageCode.parse(element.get(XmlAttribute.Lang))
      Footnote.pair(correlationId, element.getChildren, marker, which, contentLang)
