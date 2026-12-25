package org.podval.tools.publish.page

import org.podval.tools.publish.markup.{BibliographyItem, Citation, EntityKind, Footnote, Glossary, Link, PageErrorKind,
  Pb, Section, Tip, Toc, Transclusion, WikiLink}
import org.podval.tools.publish.markup.Transclusion.*
import AuthoredTransclusion.Source
import org.podval.tools.publish.path.Path
import org.podval.tools.publish.util.Strings
import org.podval.xml.{Xml, XmlAttribute, XmlElement}
import scala.util.matching.Regex

object TransclusionExpand:
  private[publish] def hasInlined(
    xml: Xml.Element,
    from: MarkupPage,
    transclusionsToo: Boolean,
    containing: Path
  ): Boolean =
    if !transclusionsToo then false
    else
      var found: Boolean = false
      def visit(element: Xml.Element, dropChildHeader: Boolean): Unit =
        if !found && !element.isNamed(XmlElement.Code.localName) then
          if WikiLink.isTranscluded(element) then
            element.getHref.filterNot(Transclusion.isObsidianBase).foreach: href =>
              val kind: Option[EntityKind] = EntityKind.forClass(element)
              from.site.pages.resolve(href, kind, from, Some(containing)).foreach: link =>
                AuthoredTransclusion(link, href) match
                  case Source.Ok(_, _, _) => found = true
                  case _ =>
          if !found then element.childElements.foreach: child =>
            if !(dropChildHeader && child.isNamed("teiHeader")) then visit(child, dropChildHeader = false)
      // Same drop as DocumentContent.selectedXml: a collection document does not publish teiHeader.
      val dropDirectHeader: Boolean =
        StoreTree.isCollectionDocument(from) && xml.isNamed("TEI")
      visit(xml, dropDirectHeader)
      found

  def expand(
    selected: Xml.Element,
    host: PageContent,
    sectionId: Option[String],
    isTerminal: Boolean
  ): (Xml.Element, Map[String, Footnote]) =
    val isChunked: Boolean = sectionId.isDefined || !isTerminal
    // A synthetic page can carry an authored file (the year index). Expansion only
    // needs that host to resolve links; the transcluded page stays a full markup page.
    val fromPage: Page = host.source.page
    val initial: List[(Page, Region)] = sectionId.toList.map(id => (fromPage, Region.Section(id)))
    val counter: Counter = Counter()
    val footnotes: FootnoteSink = FootnoteSink()
    val xml: Xml.Element = expandElement(
      selected,
      fromPage = fromPage,
      fromContent = host,
      stack = initial,
      hops = 0,
      counter = counter,
      reportErrors = !isChunked,
      host = host,
      footnotes = footnotes
    )
    (xml, footnotes.toMap)

  private final class Counter:
    private var n: Int = 0
    def next(): Int =
      n += 1
      n

  private final class FootnoteSink:
    private val buf: scala.collection.mutable.ListBuffer[(String, Footnote)] =
      scala.collection.mutable.ListBuffer.empty
    def add(id: String, footnote: Footnote): Unit = buf += (id -> footnote)
    def toMap: Map[String, Footnote] = buf.toMap

  private def expandElement(
    element: Xml.Element,
    fromPage: Page,
    fromContent: PageContent,
    stack: List[(Page, Region)],
    hops: Int,
    counter: Counter,
    reportErrors: Boolean,
    host: PageContent,
    footnotes: FootnoteSink
  ): Xml.Element =
    val expanded: Xml.Nodes = expandNodes(
      Seq(element),
      fromPage,
      fromContent,
      stack,
      hops,
      counter,
      reportErrors,
      host,
      footnotes
    )
    expanded.flatMap(_.asElement).headOption.getOrElse(element)

  private def isBaseTransclude(element: Xml.Element): Boolean =
    WikiLink.isTranscluded(element) && element.getHref.exists(isObsidianBase)

  private def expandNodes(
    nodes: Xml.Nodes,
    fromPage: Page,
    fromContent: PageContent,
    stack: List[(Page, Region)],
    hops: Int,
    counter: Counter,
    reportErrors: Boolean,
    host: PageContent,
    footnotes: FootnoteSink
  ): Xml.Nodes =
    nodes.flatMap: node =>
      node.asElement match
        case None => Seq(node)
        case Some(element) if element.isNamed(XmlElement.Code.localName) => Seq(element)
        case Some(element) if isChrome(element) => Seq(element)
        case Some(element) if isBaseTransclude(element) =>
          Seq.empty
        case Some(element) if WikiLink.isTranscluded(element) =>
          Seq(expandHop(
            element,
            fromPage,
            fromContent,
            stack,
            hops,
            counter,
            reportErrors,
            host,
            footnotes
          ))
        case Some(element) if element.isElement(XmlElement.P) =>
          val droppedBase: Boolean = element.getChildren.exists(_.asElement.exists(isBaseTransclude))
          val kids: Xml.Nodes = expandNodes(
            element.getChildren,
            fromPage,
            fromContent,
            stack,
            hops,
            counter,
            reportErrors,
            host,
            footnotes
          )
          if droppedBase && kids.forall(_.isWhitespace) then Seq.empty
          else splitParagraph(element.setChildren(kids))
        case Some(element) =>
          Seq(element.setChildren(expandNodes(
            element.getChildren,
            fromPage,
            fromContent,
            stack,
            hops,
            counter,
            reportErrors,
            host,
            footnotes
          )))

  private def splitParagraph(paragraph: Xml.Element): Xml.Nodes =
    val kids: Xml.Nodes = paragraph.getChildren
    val asides: Seq[Xml.Element] = kids.flatMap(_.asElement).filter(isChrome)
    if asides.isEmpty then Seq(paragraph)
    else if asides.size == 1 && kids.forall(node => node.isWhitespace || node.asElement.exists(isChrome))
    then asides
    else
      def dropIds(piece: Xml.Element): Xml.Element =
        piece.remove(XmlAttribute.Id).remove(XmlAttribute.XmlId)

      def loop(rest: Xml.Nodes, keepId: Boolean): Xml.Nodes =
        if rest.isEmpty then Seq.empty
        else
          val (run: Xml.Nodes, after: Xml.Nodes) = rest.span(node => !node.asElement.exists(isChrome))
          val emit: Boolean = !run.forall(_.isWhitespace)
          val runPart: Xml.Nodes =
            if !emit then Seq.empty
            else
              val piece: Xml.Element = paragraph.setChildren(run)
              Seq(if keepId then piece else dropIds(piece))
          after.headOption.flatMap(_.asElement) match
            case Some(aside) if isChrome(aside) => runPart ++ Seq(aside) ++ loop(after.tail, keepId && !emit)
            case _ => runPart
      loop(kids, keepId = true)

  private def expandHop(
    anchor: Xml.Element,
    fromPage: Page,
    fromContent: PageContent,
    stack: List[(Page, Region)],
    hops: Int,
    counter: Counter,
    reportErrors: Boolean,
    host: PageContent,
    footnotes: FootnoteSink
  ): Xml.Element =
    val hostRegion: Region = Region.hostOf(anchor, fromContent)
    val href: String = anchor.getHref.getOrElse("")
    val kind: Option[EntityKind] = EntityKind.forClass(anchor)
    val withHost: List[(Page, Region)] = stack :+ (fromPage, hostRegion)
    fromPage.site.pages.resolve(href, kind, fromPage, Some(fromContent.source.sourcePath)) match
      case None =>
        freeze(
          anchor,
          PageErrorKind.UnresolvedTransclusion,
          s"unresolved transclusion '$href'",
          reportErrors,
          host
        )
      case Some(link) =>
        AuthoredTransclusion(link, href) match
          case Source.MissingPage | Source.NonAuthored =>
            freeze(
              anchor,
              PageErrorKind.UnresolvedTransclusion,
              s"transclusion target is not authored content '$href'",
              reportErrors,
              host
            )
          case Source.UnresolvedFragment =>
            freeze(
              anchor,
              PageErrorKind.UnresolvedTransclusion,
              s"unresolved transclusion fragment '$href'",
              reportErrors,
              host
            )
          case Source.Ok(toPage, target, toContent) =>
            if hops >= Region.maxHops then
              freeze(
                anchor,
                PageErrorKind.TransclusionLoop,
                loopMessage(hops, withHost :+ (toPage, target)),
                reportErrors,
                host,
                loop = true
              )
            else if Region.wouldReenter(withHost, toPage, target, toContent) then
              freeze(
                anchor,
                PageErrorKind.TransclusionLoop,
                loopMessage(hops, withHost :+ (toPage, target)),
                reportErrors,
                host,
                loop = true
              )
            else
              fromPage.site.transclusions.cached((toPage, target)):
                regionXml(toContent, target, toPage)
              match
                case None =>
                  freeze(
                    anchor,
                    PageErrorKind.UnresolvedTransclusion,
                    s"unresolved transclusion fragment '$href'",
                    reportErrors,
                    host
                  )
                case Some(raw) =>
                  val preNested: Xml.Element = stripForCopy(raw)
                  val nestedStack: List[(Page, Region)] = withHost :+ (toPage, target)
                  val expanded: Xml.Element = preNested.setChildren(expandNodes(
                    preNested.getChildren,
                    fromPage = toPage,
                    fromContent = toContent,
                    stack = nestedStack,
                    hops = hops + 1,
                    counter = counter,
                    reportErrors = reportErrors,
                    host = host,
                    footnotes = footnotes
                  ))
                  val n: Int = counter.next()
                  val prefix: String = s"transclusion-$n-"
                  copyFootnoteClosure(expanded, toContent, prefix, footnotes)
                  val rewritten: Xml.Element = prefixDirect(expanded, n, toPage, toContent, host, reportErrors)
                  wrap(rewritten, toPage, target, toContent, anchor, href)

  private def copyFootnoteClosure(
    expanded: Xml.Element,
    toContent: PageContent,
    prefix: String,
    footnotes: FootnoteSink
  ): Unit =
    def loop(pending: Seq[String], seen: Set[String]): Unit =
      pending.headOption match
        case None => ()
        case Some(id) if seen.contains(id) => loop(pending.drop(1), seen)
        case Some(id) =>
          val inner: Seq[String] = toContent.footnotes.get(id) match
            case None => Seq.empty
            case Some(footnote) =>
              val prefixedNodes: Xml.Nodes = footnote.nodes.map: node =>
                node.asElement.fold(node)(Footnote.prefixCorrelationTree(_, prefix))
              footnotes.add(
                prefix + id,
                Footnote.remapped(
                  footnote,
                  prefix + id,
                  footnote.number,
                  footnote.scope,
                  prefixedNodes
                )
              )
              Footnote.linkIds(footnote.nodes)
          loop(pending.drop(1) ++ inner, seen + id)
    loop(Footnote.linkIds(expanded), Set.empty)

  private def loopMessage(hops: Int, stack: List[(Page, Region)]): String =
    val frames: String = stack.map((page, region) => s"${page.publishedPath}:$region").mkString(" -> ")
    s"transclusion loop after $hops hops: $frames"

  private def freeze(
    anchor: Xml.Element,
    kind: PageErrorKind,
    message: String,
    reportErrors: Boolean,
    host: PageContent,
    loop: Boolean = false
  ): Xml.Element =
    if reportErrors then host.source.error(kind, message)
    var result: Xml.Element = anchor.add(UnresolvedClass)
    if loop then result = result.add(LoopClass)
    result.setClasses(result.getClasses.filterNot(_ == Link.InternalLinkClass.name))

  private def regionXml(
    content: PageContent,
    region: Region,
    sourcePage: Page
  ): Option[Xml.Element] =
    region match
      case Region.Whole =>
        content.doc match
          case authored: AuthoredContent =>
            Some(authored.selectedXml(
              content.toc.select(content.xml, None, isTerminal = true),
              sourcePage
            ))
          case _ => None
      case Region.Section(id) =>
        content.xml.elements(el => Section.is(el) && el.getId.contains(id)).headOption
      case Region.Block(id) =>
        content.xml.elements(_.getId.contains(id)).headOption
      case Region.Preamble =>
        None

  private def stripForCopy(xml: Xml.Element): Xml.Element =
    xml.transform: element =>
      element.setChildren(element.getChildren.filterNot: node =>
        node.asElement.exists: child =>
          child.has(Toc.PlaceholderClass) || Citation.isPlaceholder(child)
      )

  private def wrap(
    copy: Xml.Element,
    sourcePage: FullMarkupPage,
    region: Region,
    sourceContent: PageContent,
    anchor: Xml.Element,
    href: String
  ): Xml.Element =
    val permalink: String = chromePermalink(sourcePage, region)
    val label: String = chromeLabel(sourcePage, region, sourceContent, anchor, href)
    val regionName: String = region match
      case Region.Whole => "whole"
      case Region.Section(_) => "section"
      case Region.Block(_) => "block"
      case Region.Preamble => "preamble"
    val sourceLink: Xml.Element = Xml
      .element(XmlElement.A)
      .add(Link.InternalLinkClass)
      .add(SourceClass)
      .setHref(permalink)
      .setText(label)
    val header: Xml.Element = Xml
      .element("header")
      .add(HeaderClass)
      .setChildren(Seq(NamedWindows.setXmlTarget(sourceLink, sourcePage)))
    val bodyNodes: Xml.Nodes = region match
      case Region.Whole => copy.getChildren
      case _ => Seq(copy)
    val body: Xml.Element = Xml
      .element(XmlElement.Div)
      .add(ContentClass)
      .setChildren(bodyNodes)
    Xml
      .element("aside")
      .add(ChromeClass)
      .set("data-source", permalink)
      .set("data-region", regionName)
      .setChildren(Seq(header, body))

  private def chromePermalink(sourcePage: FullMarkupPage, region: Region): String =
    region match
      case Region.Whole | Region.Preamble => sourcePage.publicHref()
      case Region.Section(id) => sourcePage.publicHref(Some(id))
      case Region.Block(id) => sourcePage.publicHref(Some(id))

  private def chromeLabel(
    sourcePage: FullMarkupPage,
    region: Region,
    sourceContent: PageContent,
    anchor: Xml.Element,
    href: String
  ): String =
    val pageTitle: String = sourcePage.title
    val regionTitle: String = region match
      case Region.Whole | Region.Preamble => pageTitle
      case Region.Section(id) =>
        val heading: String = sourceContent.toc.findSection(id).map(_.title).getOrElse(id)
        s"$pageTitle § $heading"
      case Region.Block(id) => s"$pageTitle § ^$id"
    val defaultText: String = s"![[$href]]"
    val inner: String = anchor.getText.trim.stripPrefix("![[").stripSuffix("]]").trim
    if inner.nonEmpty && inner != href && anchor.getText.trim != defaultText then
      region match
        case Region.Whole | Region.Preamble => inner
        case Region.Section(_) | Region.Block(_) =>
          val heading: String = regionTitle.drop(pageTitle.length)
          s"$inner$heading"
    else regionTitle

  private def prefixDirect(
    xml: Xml.Element,
    n: Int,
    sourcePage: FullMarkupPage,
    sourceContent: PageContent,
    host: PageContent,
    reportErrors: Boolean
  ): Xml.Element =
    val prefix: String = s"transclusion-$n-"
    val ids: Set[String] = directIds(xml)
    val rewritten: Xml.Element = mapDirect(xml): element =>
      var result: Xml.Element = prefixIds(element, prefix, ids)
      result = Footnote.prefixCorrelation(result, prefix)
      result = rewriteAria(result, prefix, ids)
      result = rewriteUrlReferences(result, prefix, ids)
      result = rewriteHref(result, prefix, ids, sourcePage, sourceContent, host, reportErrors)
      result = rewriteAsset(result, sourcePage)
      result = rewritePb(result, prefix, ids, sourcePage)
      result
    val chrome: Option[(String, String)] = Tip.chrome(sourcePage.languageCode, host.source.page.languageCode)
    // attachTip wraps the link. Walking back into that link wraps it again.
    mapDirect(
      rewritten,
      descendInto = element => !Glossary.tip.isRef(element) && !BibliographyItem.tip.isRef(element)
    ): element =>
      attachTips(element, sourceContent, chrome)

  private def directIds(xml: Xml.Element): Set[String] =
    def loop(element: Xml.Element): Seq[String] =
      if isChrome(element) then Seq.empty
      else element.getId.toSeq.filter(_.nonEmpty) ++ element.flatMapElements(loop)
    loop(xml).toSet

  private def mapDirect(
    xml: Xml.Element,
    descendInto: Xml.Element => Boolean = _ => true
  )(f: Xml.Element => Xml.Element): Xml.Element =
    if isChrome(xml) then xml
    else
      val self: Xml.Element = f(xml)
      if !descendInto(self) then self
      else self.setChildren(self.getChildren.map: node =>
        node.asElement match
          case Some(child) if isChrome(child) => child
          case Some(child) => mapDirect(child, descendInto)(f)
          case None => node
      )

  private def prefixIds(element: Xml.Element, prefix: String, ids: Set[String]): Xml.Element =
    var result: Xml.Element = element
    result.getId.filter(ids.contains).foreach: id =>
      result = result.setId(prefix + id)
    result.get("xml:id").filter(ids.contains).foreach: id =>
      result = result.set("xml:id", prefix + id)
    result

  private def rewriteAria(element: Xml.Element, prefix: String, ids: Set[String]): Xml.Element =
    Seq("aria-describedby", "aria-labelledby").foldLeft(element): (el, attr) =>
      el.get(attr).fold(el): value =>
        val rewritten: String = value.split(' ').toSeq.map: token =>
          val trimmed: String = token.trim
          if trimmed.isEmpty then trimmed
          else if ids.contains(trimmed) then prefix + trimmed
          else if trimmed.endsWith("-tip") && ids.contains(trimmed.dropRight(4)) then prefix + trimmed
          else trimmed
        .mkString(" ")
        el.set(attr, rewritten)

  private val urlReferenceAttributes: Seq[String] =
    Seq("clip-path", "mask", "filter", "fill", "stroke", "marker-start", "marker-mid", "marker-end")

  private val urlFragment: Regex = """url\(\s*#([^)\s]+)\s*\)""".r

  // `prefixIds` renames the target of an SVG `url(#id)` reference. The reference has to follow.
  private def rewriteUrlReferences(element: Xml.Element, prefix: String, ids: Set[String]): Xml.Element =
    urlReferenceAttributes.foldLeft(element): (el, attr) =>
      el.get(attr).fold(el): value =>
        el.set(attr, urlFragment.replaceAllIn(value, found =>
          Regex.quoteReplacement(
            if ids.contains(found.group(1)) then s"url(#$prefix${found.group(1)})" else found.matched
          )
        ))

  private def rewriteHref(
    element: Xml.Element,
    prefix: String,
    ids: Set[String],
    sourcePage: FullMarkupPage,
    sourceContent: PageContent,
    host: PageContent,
    reportErrors: Boolean
  ): Xml.Element =
    if !element.isA then element
    else if org.podval.tools.publish.markup.Section.isPermalink(element) then
      element.getHref.filter(_.startsWith("#")).fold(element): hash =>
        val id: String = hash.drop(1)
        element.setHref(sourcePage.publicHref(Some(id)))
    else element.getHref match
      case Some(href) if href.startsWith("#") =>
        val id: String = href.drop(1)
        if ids.contains(id) then element.setHref(s"#$prefix$id")
        else element.setHref(sourcePage.publicHref(Some(id)))
      case Some(href) if Link.isInternal(element) =>
        // The text node is the label and may be gone. `data-wiki-ref` is the key, not the label.
        val linkRef: String = element.get("data-wiki-ref").filter(_.nonEmpty).getOrElse(href)
        val kind: Option[EntityKind] = EntityKind.forClass(element)
        sourcePage.site.pages.resolve(linkRef, kind, sourcePage, Some(sourceContent.source.sourcePath)) match
          case None =>
            if reportErrors then
              host.source.error(
                PageErrorKind.Unresolved,
                s"unresolved internal link '$linkRef' of kind $kind: $element"
              )
            element.add(Link.UnresolvedLinkClass)
          case Some(linkTo) =>
            var result: Xml.Element = element.setHref(linkTo.url)
            if !linkTo.isIntrapage then result = NamedWindows.setXmlTarget(result, linkTo.page)
            result
      case _ =>
        element

  private def rewriteAsset(element: Xml.Element, sourcePage: FullMarkupPage): Xml.Element =
    sourcePage.source.fold(element): source =>
      sourcePage.site.pages.resolveAsset(
        element,
        sourcePage,
        source,
        reportMissing = false
      )

  private def rewritePb(
    element: Xml.Element,
    prefix: String,
    ids: Set[String],
    sourcePage: FullMarkupPage
  ): Xml.Element =
    if !Pb.is(element) then element
    else
      val originalId: Option[String] = element.getId.filter(_.nonEmpty)
      val prefixed: Xml.Element = originalId.filter(ids.contains).fold(element): id =>
        element.setId(prefix + id)
      sourcePage.site.pages.facsimilePage(sourcePage) match
        case None => prefixed
        case Some(viewer) =>
          originalId.fold(prefixed): id =>
            NamedWindows.setXmlTarget(
              prefixed.setHref(viewer.publicHref(Some(id))),
              viewer
            )

  private def attachTips(
    element: Xml.Element,
    sourceContent: PageContent,
    chrome: Option[(String, String)]
  ): Xml.Element =
    if !Link.isInternal(element) || org.podval.tools.publish.markup.Section.isPermalink(element) || WikiLink.isTranscluded(element)
    then element
    else element.getHref.flatMap: href =>
      val fragment: Option[String] = Strings.splitFirst(href, '#')._2.map(_.trim).filter(_.nonEmpty)
      fragment.flatMap: id =>
        sourceContent.glossaryDefinitions.get(id).map: definition =>
          Glossary.tip.attachTip(element, definition, chrome)
        .orElse:
          sourceContent.bibliographyDefinitions.get(id).map: definition =>
            BibliographyItem.tip.attachTip(element.add(Citation.CiteClass), definition, chrome)
    .getOrElse(element)
