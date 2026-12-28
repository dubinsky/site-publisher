package org.podval.tools.publish.markup

import org.podval.xml.{CssClass, Xml, XmlAttribute, XmlElement}
import org.podval.xml.XmlNode.{convertElements, flatMapNodes}

enum FootnoteScope derives CanEqual:
  case Document
  case Table(index: Int)
  case Nested(parentId: String)

/** `place="end"` and `place="foot"` / `place="bottom"` number and list separately. */
enum FootnoteSeries derives CanEqual:
  case End
  case Foot

  def stem: String = this match
    case End => "_footnote"
    case Foot => "_source_fn"

  def table: String = this match
    case End => "fn"
    case Foot => "sfn"

  def nested: String = this match
    case End => "n"
    case Foot => "sn"

// Details of the footnote internal representation.
object Footnote:
  final class Occurrences:
    private val seen: scala.collection.mutable.Map[String, Int] = scala.collection.mutable.Map.empty
    def next(correlationId: String): Int =
      val n: Int = seen.getOrElse(correlationId, 0) + 1
      seen(correlationId) = n
      n

  private object CorrelationId extends XmlAttribute("footnote-correlation-id")

  private object LinkClass extends CssClass("footnote-link")

  private object BodyClass extends CssClass("footnote")

  private object BackLinkClass extends CssClass("footnote-backlink")

  private object ScopeAttr extends XmlAttribute("data-footnote-scope")

  // Authored marker (TEI `@n`, DocBook `label`). Not a correlation id and not a series position.
  private object Marker extends XmlAttribute("footnote-label")

  private object SeriesAttr extends XmlAttribute("data-footnote-series")

  private val FootSeries: String = "foot"

  private val alphabet: String = "abcdefghijklmnopqrstuvwxyz"

  val tip: Tip = Tip("footnote")

  // `literal`, `programlisting`, `screen`, and `literallayout` are still the parent
  // when the child is visited; `convertCode` renames them afterwards.
  private[markup] def inVerbatim(parent: Option[Xml.Element]): Boolean =
    parent.exists(_.getName.localNameIn(verbatimParents))

  private val verbatimParents: Set[String] = Set(
    "code", "pre", "literal", "programlisting", "screen", "literallayout"
  )

  def isLink(element: Xml.Element): Boolean =
    element.has(LinkClass) && element.get(CorrelationId).isDefined

  def isBody(element: Xml.Element): Boolean = element.has(BodyClass)

  def getCorrelationId(element: Xml.Element): String = element.get(CorrelationId).get

  def prefixCorrelation(element: Xml.Element, prefix: String): Xml.Element =
    element.get(CorrelationId).fold(element)(id => element.set(CorrelationId, prefix + id))

  def prefixCorrelationTree(el: Xml.Element, prefix: String): Xml.Element =
    el.transform(prefixCorrelation(_, prefix), stopAtCode = false)

  def remapped(
    footnote: Footnote,
    correlationId: String,
    number: Int,
    scope: FootnoteScope,
    nodes: Xml.Nodes,
    parentBodyId: Option[String] = None,
    idPrefix: String = ""
  ): Footnote =
    Footnote(
      correlationId,
      number,
      nodes,
      scope,
      parentBodyId,
      footnote.authoredMarker,
      footnote.series,
      footnote.contentLang,
      idPrefix
    )

  def letterLabel(index0: Int): String =
    val q: Int = index0 / 26
    val r: Int = index0 % 26
    val ch: String = alphabet.drop(r).take(1)
    if q == 0 then ch else letterLabel(q - 1) + ch

  // Note: footnote link will end up as an <a>, but the stub is not -
  // to avoid it being assigned an id and getting resolved ;)
  def link(
    correlationId: String,
    marker: Option[String] = None,
    series: FootnoteSeries = FootnoteSeries.End
  ): Xml.Element = putMarker(
    markSeries(
      Xml
        .element(XmlElement.Span)
        .add(LinkClass)
        .set(CorrelationId, correlationId),
      series
    ),
    marker
  )

  def body(
    correlationId: String,
    content: Xml.Nodes,
    marker: Option[String] = None,
    series: FootnoteSeries = FootnoteSeries.End,
    contentLang: Option[LanguageCode] = None
  ): Xml.Element =
    val span: Xml.Element = Xml
      .element(XmlElement.Span)
      .add(BodyClass)
      .set(CorrelationId, correlationId)
      .setChildren(content)
    putMarker(
      markSeries(
        contentLang.fold(span)(code => span.set(XmlAttribute.Lang, code.authored).set("dir", code.direction)),
        series
      ),
      marker
    )

  def pair(
    correlationId: String,
    children: Xml.Nodes,
    marker: Option[String] = None,
    series: FootnoteSeries = FootnoteSeries.End,
    contentLang: Option[LanguageCode] = None
  ): Seq[Xml.Element] =
    Seq(
      link(correlationId, marker, series),
      body(correlationId, children, marker, series, contentLang)
    )

  private def markSeries(element: Xml.Element, series: FootnoteSeries): Xml.Element =
    series match
      case FootnoteSeries.End => element
      case FootnoteSeries.Foot => element.set(SeriesAttr, FootSeries)

  private def readSeries(element: Xml.Element): FootnoteSeries =
    if element.get(SeriesAttr).contains(FootSeries) then FootnoteSeries.Foot else FootnoteSeries.End

  private def putMarker(element: Xml.Element, marker: Option[String]): Xml.Element =
    marker.map(_.trim).filter(_.nonEmpty).fold(element)(element.set(Marker, _))

  private def readMarker(element: Xml.Element): Option[String] =
    element.getNonEmpty(Marker)

  private def readContentLang(element: Xml.Element): Option[LanguageCode] =
    LanguageCode.parse(element.get(XmlAttribute.Lang))

  def linkIds(xml: Xml.Element): Seq[String] = xml.gather(element =>
    Option.when(isLink(element))(getCorrelationId(element))
  )

  def linkIds(nodes: Xml.Nodes): Seq[String] =
    nodes.flatMap(node => node.asElement.fold(Seq.empty[String])(linkIds))

  /** Replace leftover containers (caller says which) with the IR bodies inside them. */
  def unwrapLeftovers(xml: Xml.Element, isContainer: Xml.Element => Boolean): Xml.Element =
    xml.transform(element =>
      element.setChildren(element.getChildren.convertElements(leftover =>
        Option.when(isContainer(leftover))(
          leftover.elements(isBody)
        )
      ))
    )

  // Page chrome is excluded by the caller, not here.
  private val everyTable: Xml.Element => Boolean =
    element => element.isElement(XmlElement.Table)

  /** Harvest bodies, append the list while stubs still have ids, then number the links. */
  def finish(
    xml: Xml.Element,
    report: PageErrorReporter,
    localTables: Boolean = false,
    isLayoutTable: Xml.Element => Boolean = everyTable,
    idPrefix: String = ""
  ): Xml.Element =
    val (combined: Map[String, Footnote], stripped: Xml.Element) = harvest(xml)
    if combined.isEmpty && linkIds(stripped).isEmpty then xml
    else
      reportOrphans(combined, stripped, report)
      val (emitted, tableGroups) = numbered(
        stripped,
        combined,
        report,
        localTables,
        isLayoutTable = isLayoutTable,
        idPrefix = idPrefix
      )
      val withBodies: Xml.Element = appendReferenced(
        stripped,
        emitted,
        chrome = report.interfaceChrome,
        isLayoutTable = isLayoutTable,
        tableGroups = tableGroups
      )
      resolveTree(withBodies, combined, emitted, attachTip = true, report)

  /** Number footnotes in document-link order; strip bodies from the tree and from parent nodes. */
  def harvest(xml: Xml.Element): (Map[String, Footnote], Xml.Element) =
    val numbers: Map[String, Int] = linkIds(xml).distinct.zipWithIndex.toMap
    val footnotes: Map[String, Footnote] = xml
      .gather(element =>
        Option.when(isBody(element)):
          val correlationId: String = element.get(CorrelationId).getOrElse:
            throw IllegalStateException(
              s"footnote body without correlation id: <${element.getName.qName} class=${element.getClasses.mkString(" ")}>"
            )
          correlationId -> Footnote(
            correlationId = correlationId,
            number = numbers.get(correlationId).fold(0)(_ + 1),
            nodes = stripInnerBodies(element.getChildren),
            marker = readMarker(element),
            series = readSeries(element),
            contentLang = readContentLang(element)
          )
      )
      .toMap
    val stripped: Xml.Element = xml.transform(element =>
      element.setChildren(element
        .getChildren
        .filterNot(_.asElement.exists(isBody))
      )
    )
    (footnotes, stripped)

  def reportOrphans(
    combined: Map[String, Footnote],
    tree: Xml.Element,
    report: PageErrorReporter
  ): Unit =
    val treeIds: Set[String] = linkIds(tree).toSet
    val innerIds: Set[String] =
      combined.values.flatMap(footnote => linkIds(footnote.nodes)).toSet
    combined.keys.foreach: id =>
      if !treeIds.contains(id) && !innerIds.contains(id) then
        report.error(PageErrorKind.OrphanFootnote, s"orphan footnote '$id'")

  /** Kind from `hostTree` (full authored tree) plus `tree`; emit-time `k` on `tree`. */
  def numbered(
    tree: Xml.Element,
    combined: Map[String, Footnote],
    report: PageErrorReporter,
    localTables: Boolean,
    hostTree: Option[Xml.Element] = None,
    hostFootnotes: Map[String, Footnote] = Map.empty,
    emitLeftovers: Boolean = true,
    isLayoutTable: Xml.Element => Boolean = everyTable,
    idPrefix: String = ""
  ): (Map[String, Footnote], Seq[(Xml.Element, Seq[String])]) =
    val hostAssigned: Assigned =
      hostTree.fold(Assigned.empty): tree =>
        assignScopes(tree, hostFootnotes, localTables, report, isLayoutTable)
    val treeAssigned: Assigned =
      assignScopes(
        tree,
        combined,
        localTables,
        report,
        isLayoutTable,
        skip = hostAssigned.kinds.keySet,
        prior = hostAssigned.kinds
      )
    val kinds: Map[String, Kind] = hostAssigned.kinds ++ treeAssigned.kinds
    val cycleIds: Set[String] = hostAssigned.cycleIds ++ treeAssigned.cycleIds
    val emitted: Map[String, Footnote] = remapEmitted(
      tree,
      combined,
      kinds,
      cycleIds,
      hostTreeIds = hostTree.fold(Set.empty[String])(linkIds(_).toSet),
      emitLeftovers = emitLeftovers,
      tableGroups = treeAssigned.tableGroups,
      idPrefix = idPrefix
    )
    (emitted, treeAssigned.tableGroups)

  // Add bodies of the footnotes referenced in the selected XML
  def appendReferenced(
    xml: Xml.Element,
    footnotes: Map[String, Footnote],
    emitLeftovers: Boolean = true,
    chrome: Option[(String, String)] = None,
    isLayoutTable: Xml.Element => Boolean = everyTable,
    tableGroups: Seq[(Xml.Element, Seq[String])] = Seq.empty
  ): Xml.Element =
    val wrapped: Xml.Element =
      if footnotes.values.exists(isTableScope) then wrapTables(xml, footnotes, tableGroups, isLayoutTable)
      else xml
    val treeIds: Seq[String] = linkIds(wrapped).distinct
    val treeDocs: Seq[Footnote] = treeIds.flatMap(footnotes.get).filter(isDocumentScope)
    // Cycle/conflict leftovers have no tree marker; chunks omit them so they are not repeated.
    val leftoverDocs: Seq[Footnote] =
      if !emitLeftovers then Seq.empty
      else
        val mentioned: Set[String] = footnotes.values.flatMap(footnote => linkIds(footnote.nodes)).toSet
        footnotes.values
          .filter: footnote =>
            isDocumentScope(footnote) &&
              !treeIds.contains(footnote.correlationId) &&
              mentioned.contains(footnote.correlationId)
          .toSeq
          .sortBy(_.number)
    val toAdd: Seq[Footnote] = treeDocs ++ leftoverDocs
    val occurrences: Map[String, Int] = occurrenceCounts(wrapped, footnotes)
    val listed: Xml.Element =
      if toAdd.isEmpty then wrapped
      else wrapped.setChildren(wrapped.getChildren ++ seriesDivs(toAdd, footnotes, table = false, occurrences))
    chrome.fold(listed): (code, dir) =>
      listed.transform: element =>
        if element.hasClass("footnotes") then element.set(XmlAttribute.Lang, code).set("dir", dir)
        else element

  def resolveLink(
    element: Xml.Element,
    combined: Map[String, Footnote],
    emitted: Map[String, Footnote],
    attachTip: Boolean,
    report: PageErrorReporter
  ): Xml.Element =
    resolveLink(element, combined, emitted, attachTip, report, withId = attachTip, occurrence = 1)

  def resolveLink(
    element: Xml.Element,
    combined: Map[String, Footnote],
    emitted: Map[String, Footnote],
    attachTip: Boolean,
    report: PageErrorReporter,
    withId: Boolean,
    occurrence: Int = 1
  ): Xml.Element =
    if !isLink(element) then element
    else
      val id: String = getCorrelationId(element)
      combined.get(id) match
        case None =>
          report.error(PageErrorKind.UnknownFootnote, s"unknown footnote '$id'")
          element.add(Link.UnresolvedLinkClass)
        case Some(_) =>
          emitted.get(id) match
            case None => element
            case Some(footnote) =>
              // Tooltip copies must not steal src ids; transclusion copies skip tips but still need them.
              val numbered: Xml.Element = footnote.link(withId = withId, occurrence = occurrence)
              if !attachTip then numbered
              else
                val content: Xml.Nodes = footnote.nodes.filterNot(_.isWhitespace)
                if content.isEmpty then numbered
                else
                  // The note's own language wins. Otherwise the tip takes the interface when the two differ.
                  val chrome: Option[(String, String)] =
                    footnote.contentLang.map(code => (code.authored, code.direction))
                      .orElse(report.interfaceChrome)
                  tip.attachTip(numbered, content, chrome)

  // gatherWithContext has one context slot; a table inside a tip would hide the tip.
  private enum Kind derives CanEqual:
    case Document
    case Table(table: Xml.Element)
    case Nested(parentId: String)

  private final class Assigned(
    val kinds: Map[String, Kind],
    val cycleIds: Set[String],
    val tableGroups: Seq[(Xml.Element, Seq[String])]
  )

  private object Assigned:
    val empty: Assigned = Assigned(Map.empty, Set.empty, Seq.empty)

  private def assignScopes(
    tree: Xml.Element,
    footnotes: Map[String, Footnote],
    localTables: Boolean,
    report: PageErrorReporter,
    isLayoutTable: Xml.Element => Boolean,
    skip: Set[String] = Set.empty,
    prior: Map[String, Kind] = Map.empty
  ): Assigned =
    val allOccs: Seq[(String, Option[Xml.Element])] =
      if !localTables then linkIds(tree).distinct.map(_ -> None)
      else collectOccurrences(tree, isLayoutTable)
    val treeOccs: Seq[(String, Option[Xml.Element])] =
      allOccs.filter((id, _) => !skip.contains(id))
    val noteOccs: Seq[(String, String)] =
      footnotes.toSeq.flatMap: (parentId, footnote) =>
        if skip.contains(parentId) then Seq.empty
        else linkIds(footnote.nodes).distinct.filterNot(skip.contains).map(_ -> parentId)
    val classified: Assigned = combine(treeOccs, noteOccs, report)
    val kindsForGroups: Map[String, Kind] = prior ++ classified.kinds
    val tableOccs: Seq[(String, Xml.Element)] = allOccs.flatMap: (id, loc) =>
      kindsForGroups.get(id) match
        case Some(Kind.Table(_)) => loc.map(id -> _)
        case _ => None
    val tableGroups: Seq[(Xml.Element, Seq[String])] =
      uniqueEq(tableOccs.map(_._2)).map: table =>
        val ids: Seq[String] = tableOccs.filter((_, element) => element eq table).map(_._1).distinct
        (table, ids)
    Assigned(classified.kinds, classified.cycleIds, tableGroups)

  /** `None` is running text; `Some(table)` is that layout table (identity). */
  private def collectOccurrences(
    element: Xml.Element,
    isLayoutTable: Xml.Element => Boolean
  ): Seq[(String, Option[Xml.Element])] =
    def loop(
      el: Xml.Element,
      insideTip: Boolean,
      nearest: Option[Xml.Element]
    ): Seq[(String, Option[Xml.Element])] =
      if isCode(el) then Seq.empty
      else
        val nextTip: Boolean = insideTip || PlainText.isTip(el)
        val nextNearest: Option[Xml.Element] =
          if nextTip then nearest
          else if isLayoutTable(el) then Some(el)
          else nearest
        val here: Seq[(String, Option[Xml.Element])] =
          if !isLink(el) then Seq.empty
          else
            val loc: Option[Xml.Element] = if nextTip then None else nextNearest
            Seq(getCorrelationId(el) -> loc)
        here ++ el.flatMapElements(loop(_, nextTip, nextNearest))
    loop(element, insideTip = false, nearest = None)

  private def combine(
    treeOccs: Seq[(String, Option[Xml.Element])],
    noteOccs: Seq[(String, String)],
    report: PageErrorReporter
  ): Assigned =
    val treeById: Map[String, Seq[Option[Xml.Element]]] = treeOccs.groupMap(_._1)(_._2)
    val notesById: Map[String, Seq[String]] = noteOccs.groupMap(_._1)(_._2)
    val ids: Seq[String] = (treeOccs.map(_._1) ++ noteOccs.map(_._1)).distinct
    val initial: Map[String, Kind] = ids.map: id =>
      val locs: Seq[Option[Xml.Element]] = treeById.getOrElse(id, Seq.empty)
      val parents: Seq[String] = notesById.getOrElse(id, Seq.empty).distinct
      val tables: Seq[Xml.Element] = uniqueEq(locs.flatten)
      val hasDocument: Boolean = locs.exists(_.isEmpty)
      val kind: Kind =
        if hasDocument && tables.nonEmpty then
          report.error(PageErrorKind.FootnoteScopeConflict, s"footnote '$id' has conflicting scopes")
          Kind.Document
        else if hasDocument then Kind.Document
        else if tables.size == 1 then Kind.Table(tables.head)
        else if tables.size > 1 then
          report.error(PageErrorKind.FootnoteScopeConflict, s"footnote '$id' has conflicting scopes")
          Kind.Document
        else if parents.size == 1 then Kind.Nested(parents.head)
        else if parents.size > 1 then
          report.error(PageErrorKind.FootnoteScopeConflict, s"footnote '$id' has conflicting scopes")
          Kind.Document
        else Kind.Document
      id -> kind
    .toMap
    val (flattened: Map[String, Kind], cycleIds: Set[String]) = flattenCycles(initial, report)
    Assigned(promoteDeep(flattened, report), cycleIds, Seq.empty)

  private def flattenCycles(
    kinds: Map[String, Kind],
    report: PageErrorReporter
  ): (Map[String, Kind], Set[String]) =
    val nested: Map[String, String] = kinds.collect:
      case (id, Kind.Nested(parentId)) => id -> parentId
    val cycleIds: Set[String] = cycleIdsOf(nested)
    if cycleIds.isEmpty then (kinds, Set.empty)
    else
      cycleIds.foreach: id =>
        report.error(PageErrorKind.FootnoteCycle, s"footnote '$id' is in a nested-footnote cycle")
      val flattened: Map[String, Kind] = kinds.map: (id, kind) =>
        if cycleIds.contains(id) then id -> Kind.Document else id -> kind
      (flattened, cycleIds)

  private def cycleIdsOf(nested: Map[String, String]): Set[String] =
    def walk(
      id: String,
      stack: List[String],
      open: Set[String],
      done: Set[String],
      found: Set[String]
    ): (Set[String], Set[String], Set[String]) =
      if done.contains(id) then (open, done, found)
      else if open.contains(id) then
        val loop: Set[String] = (id :: stack.takeWhile(_ != id)).toSet
        (open, done, found ++ loop)
      else
        nested.get(id) match
          case None => (open, done + id, found)
          case Some(parent) =>
            val (open2, done2, found2) = walk(parent, id :: stack, open + id, done, found)
            (open2 - id, done2 + id, found2)
    nested.keys.foldLeft((Set.empty[String], Set.empty[String], Set.empty[String])):
      case ((open, done, found), id) =>
        val (_, done2, found2) = walk(id, Nil, open, done, found)
        (Set.empty, done2, found2)
    ._3

  private def promoteDeep(kinds: Map[String, Kind], report: PageErrorReporter): Map[String, Kind] =
    def depthAndOutermost(id: String): (Int, String) =
      def walk(current: String, depth: Int, seen: Set[String]): (Int, String) =
        if seen.contains(current) then (depth, current)
        else kinds.get(current) match
          case Some(Kind.Nested(parent)) => walk(parent, depth + 1, seen + current)
          case _ => (depth, current)
      walk(id, 0, Set.empty)
    kinds.map: (id, kind) =>
      kind match
        case Kind.Nested(_) =>
          val (depth, outermost) = depthAndOutermost(id)
          if depth > 1 then
            report.error(PageErrorKind.FootnoteNesting, s"footnote '$id' is nested deeper than one level")
            id -> Kind.Nested(outermost)
          else id -> kind
        case _ => id -> kind

  private def remapEmitted(
    tree: Xml.Element,
    combined: Map[String, Footnote],
    kinds: Map[String, Kind],
    cycleIds: Set[String],
    hostTreeIds: Set[String],
    emitLeftovers: Boolean,
    tableGroups: Seq[(Xml.Element, Seq[String])],
    idPrefix: String
  ): Map[String, Footnote] =
    val treeDocumentIds: Seq[String] =
      linkIds(tree).distinct.filter(id => kinds.get(id).contains(Kind.Document))
    val mentionedInBodies: Seq[String] =
      combined.keys.toSeq.sorted.flatMap: parentId =>
        combined.get(parentId).toSeq.flatMap(footnote => linkIds(footnote.nodes))
      .distinct
    val fromBodies: Seq[String] = mentionedInBodies.filter(cycleIds.contains)
    // Chunks omit leftover bodies; numbering those ids would href a missing target.
    val leftoverCycle: Seq[String] =
      if !emitLeftovers then Seq.empty
      else
        cycleIds.toSeq.sorted.filterNot(id => treeDocumentIds.contains(id) || fromBodies.contains(id))
    val taken: Set[String] = (treeDocumentIds ++ fromBodies ++ leftoverCycle).toSet
    // Inner-only conflict has no host tree site; a call site on another chunk is not leftover.
    val leftoverDocument: Seq[String] =
      if !emitLeftovers then Seq.empty
      else
        mentionedInBodies.filter: id =>
          !taken.contains(id) &&
            kinds.get(id).contains(Kind.Document) &&
            !hostTreeIds.contains(id)
    val documentIds: Seq[String] =
      (treeDocumentIds ++ fromBodies ++ leftoverCycle ++ leftoverDocument).distinct
    val documentEmitted: Seq[(String, Footnote)] =
      numberBySeries(documentIds, combined): (id, footnote, n) =>
        remapped(footnote, id, n, FootnoteScope.Document, footnote.nodes, idPrefix = idPrefix)
    val tableEmitted: Seq[(String, Footnote)] =
      tableGroups.zipWithIndex.flatMap: (group, index) =>
        val ids: Seq[String] = group._2
        val k: Int = index + 1
        numberBySeries(ids, combined): (id, footnote, n) =>
          remapped(footnote, id, n, FootnoteScope.Table(k), footnote.nodes, idPrefix = idPrefix)
    val parents: Map[String, Footnote] = (documentEmitted ++ tableEmitted).toMap
    val nestedEmitted: Seq[(String, Footnote)] =
      parents.toSeq.flatMap: (parentId, parent) =>
        numberBySeries(nestedIdsFor(parentId, kinds, combined), combined): (id, footnote, n) =>
          remapped(
            footnote,
            id,
            n,
            FootnoteScope.Nested(parentId),
            footnote.nodes,
            Some(parent.bodyId),
            idPrefix = idPrefix
          )
    (documentEmitted ++ tableEmitted ++ nestedEmitted).toMap

  private def nestedIdsFor(
    parentId: String,
    kinds: Map[String, Kind],
    combined: Map[String, Footnote]
  ): Seq[String] =
    val nested: Set[String] = kinds.collect:
      case (id, Kind.Nested(p)) if p == parentId => id
    .toSet
    val fromNodes: Seq[String] = combined.get(parentId).toSeq
      .flatMap(footnote => linkIds(footnote.nodes).distinct)
      .filter(nested.contains)
    val leftover: Seq[String] = nested.toSeq.sorted.filterNot(fromNodes.contains)
    fromNodes ++ leftover

  private def wrapTables(
    element: Xml.Element,
    footnotes: Map[String, Footnote],
    groups: Seq[(Xml.Element, Seq[String])],
    isLayoutTable: Xml.Element => Boolean,
    insideTip: Boolean = false
  ): Xml.Element =
    if isCode(element) then element
    else
      val nextTip: Boolean = insideTip || PlainText.isTip(element)
      val withChildren: Xml.Element = element.setChildren(
        element.getChildren.map: child =>
          child.asElement.fold(child)(el => wrapTables(el, footnotes, groups, isLayoutTable, nextTip))
      )
      if nextTip || !isLayoutTable(element) then withChildren
      else
        val ids: Seq[String] = groups
          .find((table, _) => table eq element)
          .map(_._2)
          .getOrElse(Seq.empty)
          .filter(id => footnotes.get(id).exists(isTableScope))
        if ids.isEmpty then withChildren
        else
          val notes: Seq[Footnote] = ids.flatMap(footnotes.get)
          val lists: Seq[Xml.Element] = seriesDivs(
            notes,
            footnotes,
            table = true,
            occurrenceCounts(element, footnotes)
          )
          Xml
            .element(XmlElement.Div)
            .addClass("table-with-notes")
            .setChildren(withChildren +: lists)

  private def emitBody(
    footnote: Footnote,
    footnotes: Map[String, Footnote],
    occurrences: Map[String, Int]
  ): Xml.Element =
    footnote.body(nestedChildren(footnote, footnotes), occurrences)

  private def occurrenceCounts(
    tree: Xml.Element,
    footnotes: Map[String, Footnote]
  ): Map[String, Int] =
    val ids: Seq[String] = linkIds(tree) ++ footnotes.values.toSeq.flatMap(footnote => linkIds(footnote.nodes))
    ids.groupBy(identity).view.mapValues(_.size).toMap

  private def nestedChildren(parent: Footnote, footnotes: Map[String, Footnote]): Seq[Footnote] =
    footnotes.values
      .filter: child =>
        child.scope match
          case FootnoteScope.Nested(parentId) => parentId == parent.correlationId
          case _ => false
      .toSeq
      .sortBy(_.number)

  private def isCode(element: Xml.Element): Boolean =
    element.isNamed(XmlElement.Code.localName)

  private def uniqueEq(tables: Seq[Xml.Element]): Seq[Xml.Element] =
    tables.foldLeft(Seq.empty[Xml.Element]): (acc, table) =>
      if acc.exists(_ eq table) then acc else acc :+ table

  private def isTableScope(footnote: Footnote): Boolean =
    footnote.scope match
      case FootnoteScope.Table(_) => true
      case _ => false

  private def isDocumentScope(footnote: Footnote): Boolean =
    footnote.scope == FootnoteScope.Document

  /** Source footnotes, then encoder endnotes. Each series keeps the order it arrived in. */
  private def seriesDivs(
    notes: Seq[Footnote],
    footnotes: Map[String, Footnote],
    table: Boolean,
    occurrences: Map[String, Int]
  ): Seq[Xml.Element] =
    Seq(FootnoteSeries.Foot, FootnoteSeries.End).flatMap: series =>
      val ofSeries: Seq[Footnote] = notes.filter(_.series == series)
      if ofSeries.isEmpty then Seq.empty
      else
        val base: Xml.Element = Xml.element(XmlElement.Div).addClass("footnotes")
        val classed: Xml.Element =
          val withTable: Xml.Element = if table then base.addClass("table-footnotes") else base
          if series == FootnoteSeries.Foot then withTable.addClass("source-footnotes") else withTable
        Seq(classed.setChildren(ofSeries.map(emitBody(_, footnotes, occurrences))))

  /** Number each series from 1, in `ids` order. */
  private def numberBySeries(
    ids: Seq[String],
    combined: Map[String, Footnote]
  )(
    make: (String, Footnote, Int) => Footnote
  ): Seq[(String, Footnote)] =
    Seq(FootnoteSeries.End, FootnoteSeries.Foot).flatMap: series =>
      ids.filter(id => combined.get(id).exists(_.series == series)).zipWithIndex.flatMap: (id, index) =>
        combined.get(id).map(footnote => id -> make(id, footnote, index + 1))

  private def stripInnerBodies(nodes: Xml.Nodes): Xml.Nodes =
    nodes.flatMapNodes: node =>
      node.asElement match
        case Some(el) if isBody(el) => Seq.empty
        case Some(el) => Seq(el.setChildren(stripInnerBodies(el.getChildren)))
        case None => Seq(node)

  private def resolveTree(
    element: Xml.Element,
    combined: Map[String, Footnote],
    emitted: Map[String, Footnote],
    attachTip: Boolean,
    report: PageErrorReporter
  ): Xml.Element =
    resolveTree(element, combined, emitted, attachTip, report, Occurrences())

  private def resolveTree(
    element: Xml.Element,
    combined: Map[String, Footnote],
    emitted: Map[String, Footnote],
    attachTip: Boolean,
    report: PageErrorReporter,
    occurrences: Occurrences
  ): Xml.Element =
    val occurrence: Int =
      if attachTip && isLink(element) then occurrences.next(getCorrelationId(element))
      else 1
    val resolved: Xml.Element = resolveLink(
      element,
      combined,
      emitted,
      attachTip,
      report,
      withId = attachTip,
      occurrence = occurrence
    )
    resolved.setChildren(resolved.getChildren.map: child =>
      child.asElement.fold(child): el =>
        resolveTree(
          el,
          combined,
          emitted,
          attachTip && !PlainText.isTip(el),
          report,
          occurrences
        )
    )

final class Footnote(
  val correlationId: String,
  val number: Int,
  val nodes: Xml.Nodes,
  val scope: FootnoteScope = FootnoteScope.Document,
  parentBodyId: Option[String] = None,
  marker: Option[String] = None,
  val series: FootnoteSeries = FootnoteSeries.End,
  val contentLang: Option[LanguageCode] = None,
  val idPrefix: String = ""
):
  // Blank is absent. `remapped` copies this so chunks and transclusion keep it.
  private val authoredMarker: Option[String] = marker.map(_.trim).filter(_.nonEmpty)

  // Fragment ids use the series. The authored marker is only the visible text.
  private def seriesLabel: String = scope match
    case FootnoteScope.Document => number.toString
    case FootnoteScope.Table(_) => Footnote.letterLabel(number - 1)
    case FootnoteScope.Nested(_) => Footnote.letterLabel(number - 1)

  private def markerText: String = authoredMarker.getOrElse(seriesLabel)

  private def linkId: String = linkIdFor(1)

  private def linkIdFor(occurrence: Int): String =
    val base: String = scope match
      case FootnoteScope.Document => s"$idPrefix${series.stem}_src_$number"
      case FootnoteScope.Table(k) => s"${idPrefix}_table_${k}_${series.table}_src_$seriesLabel"
      case FootnoteScope.Nested(_) => s"${parentBodyId.getOrElse("")}_${series.nested}_src_$seriesLabel"
    if occurrence <= 1 then base else s"${base}_$occurrence"

  private[markup] def bodyId: String = scope match
    case FootnoteScope.Document => s"$idPrefix${series.stem}_$number"
    case FootnoteScope.Table(k) => s"${idPrefix}_table_${k}_${series.table}_$seriesLabel"
    case FootnoteScope.Nested(_) => s"${parentBodyId.getOrElse("")}_${series.nested}_$seriesLabel"

  private def scopeName: Option[String] = scope match
    case FootnoteScope.Document => None
    case FootnoteScope.Table(_) => Some("table")
    case FootnoteScope.Nested(_) => Some("nested")

  def link(withId: Boolean = true, occurrence: Int = 1): Xml.Element =
    val result: Xml.Element = Xml
      .element(XmlElement.A)
      .add(Footnote.LinkClass)
      .setHref(s"#$bodyId")
      .setText(markerText)
    val withScope: Xml.Element = scopeName.fold(result)(result.set(Footnote.ScopeAttr, _))
    val marked: Xml.Element = Footnote.markSeries(withScope, series)
    if withId then marked.setId(linkIdFor(occurrence)) else marked

  def body(nested: Seq[Footnote] = Seq.empty, occurrences: Map[String, Int] = Map.empty): Xml.Element =
    val count: Int = occurrences.getOrElse(correlationId, 1).max(1)
    val backs: Xml.Nodes = (1 to count).map(backLink)
    val kids: Xml.Nodes =
      if nested.isEmpty then backs ++ nodes
      else
        val list: Xml.Element = Xml
          .element(XmlElement.Span)
          .addClass("footnotes")
          .addClass("nested-footnotes")
          .setChildren(nested.map(child => child.body(Seq.empty, occurrences)))
        (backs ++ nodes) :+ list
    val result: Xml.Element = Xml
      .element(XmlElement.Span)
      .add(Footnote.BodyClass)
      .setId(bodyId)
      .setChildren(kids)
    val withScope: Xml.Element = scopeName.fold(result)(result.set(Footnote.ScopeAttr, _))
    val marked: Xml.Element = Footnote.markSeries(withScope, series)
    contentLang.fold(marked): code =>
      marked.set(XmlAttribute.Lang, code.authored).set("dir", code.direction)

  private def backLink(occurrence: Int): Xml.Element = Footnote.markSeries(
    Xml
      .element(XmlElement.A)
      .add(Footnote.BackLinkClass)
      .setHref(s"#${linkIdFor(occurrence)}")
      .setText(markerText),
    series
  )
