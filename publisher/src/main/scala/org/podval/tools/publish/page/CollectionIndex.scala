package org.podval.tools.publish.page

import org.podval.metadata.{Language, TermCatalog}
import org.podval.tools.publish.markup.{CollectionPart, DocumentHeader, Messages, PageErrorKind,
  PageErrorReporter, PageType, Pb, TeiMarkup}
import org.podval.tools.publish.site.Site
import org.podval.xml.{CssClass, Xml, XmlElement}

/** Collection directory index: collector `table.collection-index`, generated at render.
  * Originals are rows; `{base}-{xx}` translations are Язык links, not rows. */
object CollectionIndex:
  object TableClass extends CssClass("collection-index")

  final class Column(
    val heading: String,
    val cssClass: String
  )

  private def columns(terms: TermCatalog)(using Language.Spec): Seq[Column] = Seq(
    Column(Messages.text("doc.description"), "description"),
    Column(Messages.text("doc.date"), "date"),
    Column(Messages.text("doc.who"), "author"),
    Column(Messages.text("doc.to"), "addressee"),
    Column(terms.heading("language"), "language"),
    Column(terms.heading("document"), "document"),
    Column(terms.pluralHeading("page"), "pages"),
    Column(Messages.text("doc.transcriber"), "transcriber")
  )

  def generate(page: Page, store: CollectionContent): Xml.Element =
    given Language.Spec = page.site.languageSpec
    val originals: Seq[Page] = listingOriginals(page)
    val parts: Seq[(Option[Xml.Element], Seq[Page])] = splitParts(page, store.parts, originals)
    val cols: Seq[Column] = columns(page.site.terms)
    val header: Xml.Element = Xml.element("thead").setChildren(Seq(
      Xml.element(XmlElement.Tr).setChildren(cols.map: column =>
        Xml.element(XmlElement.Th).addClass(column.cssClass).set("scope", "col").setText(column.heading): Xml.Node
      )
    ))
    val body: Xml.Element = Xml.element("tbody").setChildren(
      parts.flatMap((title, documents) =>
        titleRow(page, title).toSeq ++ documents.map(documentRow(store, _, cols))
      ).map(el => el: Xml.Node)
    )
    val table: Xml.Element =
      Xml.element(XmlElement.Table).add(TableClass).setChildren(Seq(header, body))
    val scroll: Xml.Element =
      Xml.element(XmlElement.Div).addClass("collection-scroll").setChildren(Seq(table))
    TeiMarkup.finishFootnotes(
      Xml.element(XmlElement.Div).setChildren(counts(page.site, store, originals) :+ scroll),
      page.source.getOrElse(PageErrorReporter.Silent)
    )

  def listingChildren(store: StoreContent, children: List[Page]): List[Page] =
    store match
      case _: CollectionContent =>
        children.filterNot(page => page.isTranslation || page.isReading)
      case _: PlainStore =>
        children

  def originalsUnder(directory: DirectoryPage): List[Page] =
    directory.site.pages.pages
      .filterNot(_.isDirectory)
      .filter(page => page.listedInDirectory || page.leafIndex)
      .filter(_.path.path.init == directory.path.path.init)
      .filterNot(_.isTranslation)
      .filterNot(_.isReading)
      .sortBy(_.baseName)

  private def listingOriginals(page: Page): Seq[Page] =
    page match
      case directory: DirectoryPage =>
        directory.storeChildren.getOrElse(originalsUnder(directory))
      case _ => Seq.empty

  private def documentRow(store: CollectionContent, document: Page, cols: Seq[Column]): Xml.Element =
    val header: Option[DocumentHeader] = document.doc.flatMap(_.documentHeader)
    val values: Seq[Xml.Nodes] = Seq(
      convertedNodes(document, header.flatMap(_.description).fold(Seq.empty)(_.getChildren)),
      convertedNodes(document, DocumentHeaderTable.dateCell(header)),
      convertedNodes(document, DocumentHeaderTable.joinedInner(header.toSeq.flatMap(_.authors))),
      convertedNodes(document, header.flatMap(_.addressee).toSeq.map(el => el: Xml.Node)),
      languageCell(document),
      Seq(documentLink(document, document.baseName)),
      pagesCell(document, header, store.pageType),
      convertedNodes(document, DocumentHeaderTable.joinedInner(header.toSeq.flatMap(_.transcribers)))
    )
    val cells: Seq[Xml.Element] = cols.zip(values).map((column, nodes) => cell(column, nodes))
    Xml.element(XmlElement.Tr).setChildren(cells.map(el => el: Xml.Node))

  private def languageCell(document: Page): Xml.Nodes =
    val own: Seq[Xml.Node] =
      document.source.flatMap(_.fileLanguage).toSeq.map(code =>
        Xml.text(Alternates.autonym(code))
      )
    val links: Seq[Xml.Node] = document.site.pages.alternates.others(document).map: member =>
      langLink(member.page, Alternates.autonym(member)): Xml.Node
    broken(own ++ links)

  /** One name is that node. More than one is separated by `<br/>`, with no space text node. */
  private def broken(nodes: Seq[Xml.Node]): Xml.Nodes =
    nodes match
      case Seq() => Seq.empty
      case head +: tail =>
        head +: tail.flatMap(node => Seq(Xml.element(XmlElement.Br): Xml.Node, node))

  private def pagesCell(document: Page, header: Option[DocumentHeader], pageType: PageType): Xml.Nodes =
    val groups: Seq[Xml.Nodes] = header.toSeq.flatMap(_.pbs).flatMap: pb =>
      pb.n.toSeq.map: n =>
        Seq(
          NamedWindows.setXmlTarget(
            Xml.element(XmlElement.A)
              .setHref(document.publicHref(Some(Pb.pageId(n))))
              .setText(pageType.displayName(n)),
            document
          ): Xml.Node
        )
    groups match
      case Seq() => Seq.empty
      case Seq(one) => one
      case many => many.reduce((left, right) => left ++ Seq(Xml.text(" ")) ++ right)

  /** Document total and one closed disclosure per non-zero leaf count, on one line above the table. */
  private def counts(site: Site, store: CollectionContent, originals: Seq[Page])(using Language.Spec): Seq[Xml.Node] =
    val ordered: Seq[Page] = originals.sortBy(_.baseName)
    val headers: Seq[(Page, DocumentHeader)] = ordered.flatMap: document =>
      document.doc.flatMap(_.documentHeader).map(document -> _)
    val missing: Seq[(Page, Pb)] = headers.flatMap: (document, header) =>
      header.pbs.filter(pb => pb.isMissing && pb.n.isDefined).map(document -> _)
    val untranscribed: Seq[(Page, String)] = headers.flatMap: (document, header) =>
      if header.hasBodyText then Seq.empty
      else header.pbs.flatMap: pb =>
        pb.n.filter(_ => !pb.isMissing).map(document -> _)
    def leaves(keep: Pb => Boolean): Seq[Xml.Element] =
      missing.filter((_, pb) => keep(pb)).flatMap: (document, pb) =>
        pb.n.map(n => leafLink(store, document, n))
    val gaps: Seq[Xml.Element] = Seq(
      leafDisclosure(Messages.text("collection.missingEmpty", "n" -> leaves(_.isEmpty).length), leaves(_.isEmpty)),
      leafDisclosure(
        Messages.text("collection.missingText", "n" -> leaves(pb => !pb.isEmpty).length),
        leaves(pb => !pb.isEmpty)
      ),
      leafDisclosure(
        Messages.text("collection.untranscribed", "n" -> untranscribed.length),
        untranscribed.map((document, n) => leafLink(store, document, n))
      )
    ).flatten
    Seq(countLine(site, ordered.length, gaps))

  private def countLine(site: Site, documents: Int, gaps: Seq[Xml.Element])(using Language.Spec): Xml.Element =
    val word: String = site.terms.cardinal("document", documents)
    val shown: String = site.languageSpec.language.get.sentenceCase(word)
    Xml.element(XmlElement.Div).addClass("collection-counts").setChildren(
      (Xml.text(Messages.text("collection.counts", "documents" -> shown, "n" -> documents)): Xml.Node) +:
        gaps.map(gap => gap: Xml.Node)
    )

  private def leafDisclosure(summary: String, links: Seq[Xml.Element]): Option[Xml.Element] =
    Option.when(links.nonEmpty):
      Xml.element(XmlElement.Details).addClass("collection-gap").setChildren(Seq(
        Xml.element(XmlElement.Summary).setText(summary),
        Xml.element(XmlElement.P).setChildren(spaced(links))
      ))

  private def leafLink(store: CollectionContent, document: Page, n: String): Xml.Element =
    NamedWindows.setXmlTarget(
      Xml.element(XmlElement.A)
        .setHref(document.publicHref(Some(Pb.pageId(n))))
        .setText(store.pageType.displayName(n)),
      document
    )

  private def spaced(nodes: Seq[Xml.Element]): Xml.Nodes =
    nodes match
      case Seq() => Seq.empty
      case head +: tail => (head: Xml.Node) +: tail.flatMap(node => Seq(Xml.text(" "), node: Xml.Node))

  private def titleRow(page: Page, title: Option[Xml.Element])(using Language.Spec): Option[Xml.Element] =
    title.map: xml =>
      val inner: Xml.Element = Xml.element(XmlElement.Span).addClass("part-title")
        .setChildren(convertedNodes(page, xml.getChildren))
      Xml.element(XmlElement.Tr).setChildren(Seq(
        Xml.element(XmlElement.Td)
          .set("colspan", columns(page.site.terms).length.toString)
          .setChildren(Seq(inner: Xml.Node)): Xml.Node
      ))

  private def cell(column: Column, nodes: Xml.Nodes): Xml.Element =
    Xml.element(XmlElement.Td).addClass(column.cssClass).set("data-label", column.heading).setChildren(nodes)

  private def documentLink(document: Page, text: String): Xml.Element =
    NamedWindows.setXmlTarget(
      Xml.element(XmlElement.A).setHref(document.publicHref()).setText(text),
      document
    )

  private def langLink(translation: Page, code: String): Xml.Element =
    documentLink(translation, code)

  private def convertedNodes(page: Page, nodes: Xml.Nodes): Xml.Nodes =
    if nodes.isEmpty then Seq.empty
    else PageHeader.resolvedFragment(page, Xml.element(XmlElement.Span).setChildren(nodes)).getChildren

  private def splitParts(
    page: Page,
    parts: Seq[CollectionPart],
    documents: Seq[Page]
  ): Seq[(Option[Xml.Element], Seq[Page])] =
    if parts.isEmpty then Seq((None, documents))
    else split(page, Seq.empty, parts, documents)

  @scala.annotation.tailrec
  private def split(
    page: Page,
    result: Seq[(Option[Xml.Element], Seq[Page])],
    parts: Seq[CollectionPart],
    documents: Seq[Page]
  ): Seq[(Option[Xml.Element], Seq[Page])] =
    if parts.isEmpty then
      if documents.nonEmpty then
        error(page, "Documents left over: " + documents.map(_.baseName).mkString(", "))
        result :+ (None, documents)
      else result
    else if documents.isEmpty then
      error(page, s"No documents for part from=${partFrom(parts.head)}")
      split(page, result, parts.tail, documents)
    else if parts.length == 1 then
      result :+ take(page, parts.head, documents)
    else
      val nextFrom: String = partFrom(parts.tail.head)
      val (partDocuments: Seq[Page], tail: Seq[Page]) = documents.span(doc => doc.baseName != nextFrom)
      split(page, result :+ take(page, parts.head, partDocuments), parts.tail, tail)

  private def take(
    page: Page,
    part: CollectionPart,
    documents: Seq[Page]
  ): (Option[Xml.Element], Seq[Page]) =
    if documents.isEmpty then
      error(page, s"No documents for part from=${partFrom(part)}")
      (part.title, documents)
    else
      if documents.head.baseName != partFrom(part) then
        error(page, s"Incorrect 'from' document: expected ${partFrom(part)}, got ${documents.head.baseName}")
      (part.title, documents)

  private def partFrom(part: CollectionPart): String =
    part.file.fold(_ => part.from, _.name)

  private def error(page: Page, message: String): Unit =
    page.sourcePath.foreach: sourcePath =>
      page.site.error(sourcePath, PageErrorKind.InvalidAttribute, message)
