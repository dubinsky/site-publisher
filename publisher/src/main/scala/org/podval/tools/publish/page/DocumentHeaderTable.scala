package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.markup.{DocumentHeader, LanguageCode, Messages}
import org.podval.tools.publish.util.IdGenerator
import org.podval.xml.{CssClass, Xml, XmlAttribute, XmlElement}

object DocumentHeaderTable:
  object DocumentHeaderClass extends CssClass("document-header")

  private[page] def of(page: MarkupPage): Option[Xml.Element] =
    given Language.Spec = page.site.languageSpec
    val tipIds: IdGenerator = IdGenerator("_header_tip")
    page.doc.flatMap(_.documentHeader).filter(meta => !meta.isEmpty && StoreTree.isCollectionDocument(page)).flatMap: meta =>
      val description: Xml.Element =
        val cell: Xml.Element = valueTd(convertedNodes(page, meta.description.fold(Seq.empty[Xml.Node])(_.getChildren), tipIds))
        meta.description.flatMap(xmlLang).fold(cell): code =>
          cell.set(XmlAttribute.Lang, code.authored).set("dir", code.direction)
      val rows: Seq[Xml.Element] = Seq(
        headerRow(Messages.text("doc.description"), description),
        headerRow(Messages.text("doc.date"), keptCell(page, dateCell(Some(meta)), tipIds)),
        headerRow(Messages.text("doc.who"), whoCell(page, meta.authors, tipIds)),
        headerRow(Messages.text("doc.to"), addresseeCell(page, meta.addressee, tipIds)),
        headerRow(Messages.text("doc.transcriber"), keptCell(page, joinedInner(meta.transcribers), tipIds)),
        headerRow(Messages.text("doc.translation"), keptCell(page, joinedInner(meta.translators), tipIds))
      ).flatten
      Option.when(rows.nonEmpty)(
        Xml.element(XmlElement.Table).add(DocumentHeaderClass).setChildren(rows)
      )

  /** A line whose converted value has no text is omitted. `?` and other authored text stay. */
  private def headerRow(heading: String, cell: Xml.Element): Option[Xml.Element] =
    Option.when(hasVisibleContent(cell.getChildren))(
      Xml.element(XmlElement.Tr).setChildren(Seq(
        Xml.element(XmlElement.Td).addClass("heading").setText(heading),
        cell
      ))
    )

  private def valueTd(nodes: Xml.Nodes): Xml.Element =
    Xml.element(XmlElement.Td).addClass("value").setChildren(nodes)

  /** Editorial cell. A kept `date`, or a span that replaced a discarded wrapper, is inline, so it needs `dir`. */
  private def keptCell(page: Page, nodes: Xml.Nodes, tipIds: IdGenerator): Xml.Element =
    valueTd(dirWhereKept(convertedNodes(page, nodes, tipIds)))

  private def whoCell(page: MarkupPage, authors: Seq[Xml.Element], tipIds: IdGenerator): Xml.Element =
    val value: Xml.Nodes = dirWhereKept(convertedNodes(page, joinedInner(authors), tipIds))
    val cell: Xml.Element = valueTd(value)
    // A text-only author is not an element. Groups are the `", "` joins, not the element list.
    def groups(nodes: Xml.Nodes): Seq[Xml.Nodes] =
      if nodes.isEmpty then Seq.empty
      else
        val (group, rest) = nodes.span(node => !node.asText.contains(nameJoin))
        group +: (if rest.isEmpty then Seq.empty else groups(rest.drop(1)))
    val langs: Seq[Option[LanguageCode]] = groups(value).map: group =>
      val found: Seq[Option[LanguageCode]] = group.flatMap(_.asElement).map(htmlLang)
      found.flatten.distinct match
        case Seq(code) if found.forall(_.isDefined) => Some(code)
        case _ => None
    if !containsLang(value) then withUnmarkedDocumentLang(page, cell, value)
    else langs.flatten.distinct match
      case Seq(code) if langs.forall(_.isDefined) =>
        cell.set(XmlAttribute.Lang, code.authored).set("dir", code.direction)
      case _ => cell.setChildren(value.map: node =>
        node.asElement match
          case Some(el) if !el.isNamed("span") => withContentDir(el)
          case _ => node
      )

  private def addresseeCell(page: MarkupPage, addressee: Option[Xml.Element], tipIds: IdGenerator): Xml.Element =
    val value: Xml.Nodes = convertedNodes(page, addressee.toSeq.map(el => el: Xml.Node), tipIds)
    val cell: Xml.Element = valueTd(value)
    value.flatMap(_.asElement) match
      case Seq(el) =>
        htmlLang(el).fold(withUnmarkedDocumentLang(page, cell, value)): _ =>
          val directed: Xml.Node = withContentDir(el)
          cell.setChildren(value.map(node => if node.asElement.exists(_ eq el) then directed else node))
      case _ =>
        if containsLang(value) then cell else withUnmarkedDocumentLang(page, cell, value)

  /** An unmarked name in another script inherits the store header. Hebrew letters still take the document language. */
  private def withUnmarkedDocumentLang(page: MarkupPage, cell: Xml.Element, nodes: Xml.Nodes): Xml.Element =
    val code: LanguageCode = page.languageCode
    if code.direction == "ltr" || hasDocumentScript(code, visibleText(nodes)) then
      page.withDocumentLang(cell)
    else cell

  private def visibleText(nodes: Xml.Nodes): String =
    nodes.map(visibleTextNode).mkString

  private def visibleTextNode(node: Xml.Node): String =
    node.asText.orElse(node.asElement.map(el => visibleText(el.getChildren))).getOrElse("")

  private def hasDocumentScript(code: LanguageCode, text: String): Boolean =
    val hit: Character.UnicodeBlock => Boolean = code.scriptFamily
    def rest(text: String): Boolean =
      if text.isEmpty then false
      else
        val cp: Int = text.codePointAt(0)
        val block: Character.UnicodeBlock = Character.UnicodeBlock.of(cp)
        (block != null && hit(block)) || rest(text.substring(Character.charCount(cp)))
    rest(text)

  /** Same string `copyContentLang` copies. */
  private def xmlLang(element: Xml.Element): Option[LanguageCode] =
    LanguageCode.parse(element.get(XmlAttribute.XmlLang))

  private def htmlLang(element: Xml.Element): Option[LanguageCode] =
    LanguageCode.parse(element.get(XmlAttribute.Lang))

  private def containsLang(nodes: Xml.Nodes): Boolean =
    nodes.exists(node => node.asElement.exists(el => htmlLang(el).isDefined || containsLang(el.getChildren)))

  /** Inline `lang` does not isolate. */
  private def withContentDir(element: Xml.Element): Xml.Element =
    htmlLang(element).fold(element)(code => element.set("dir", code.direction))

  /** A discarded `author`, `editor`, or dateless `date` keeps its `xml:lang` on a span. */
  private def discardedChildren(element: Xml.Element): Xml.Nodes =
    xmlLang(element).fold(element.getChildren): code =>
      Seq(Xml.element(XmlElement.Span).set(XmlAttribute.XmlLang, code.authored).setChildren(element.getChildren))

  private def dirWhereKept(nodes: Xml.Nodes): Xml.Nodes =
    def walk(nodes: Xml.Nodes): Xml.Nodes =
      nodes.map(node => node.asElement.fold(node) { el =>
        val walked: Xml.Element = el.setChildren(walk(el.getChildren))
        xmlLang(walked) match
          case Some(code) if walked.isNamed("span") =>
            walked.set(XmlAttribute.Lang, code.authored).set("dir", code.direction)
          case _ if walked.isNamed("date") => withContentDir(walked)
          case _ => walked
      })
    walk(nodes)

  private def hasVisibleContent(nodes: Xml.Nodes): Boolean =
    nodes.exists(hasVisibleNode)

  private def hasVisibleNode(node: Xml.Node): Boolean =
    node.asText.exists(_.trim.nonEmpty) ||
      node.asElement.exists(_.getChildren.exists(hasVisibleNode))

  private[page] def dateCell(header: Option[DocumentHeader]): Xml.Nodes =
    header.fold(Seq.empty[Xml.Node]): meta =>
      meta.date.fold(Seq.empty[Xml.Node]): el =>
        val notes: Xml.Nodes = el.childrenNamed("note")
        meta.citationWhen match
          case Some(when) => Seq(el.setChildren(Seq(Xml.text(when)) ++ notes))
          case None if meta.temporalDate => Seq(el)
          case None => discardedChildren(el)

  private val nameJoin: String = ", "

  private[page] def joinedInner(elements: Seq[Xml.Element]): Xml.Nodes =
    NodeJoin.groups(elements.map(discardedChildren), Xml.text(nameJoin))

  private[page] def convertedNodes(page: Page, nodes: Xml.Nodes, tipIds: IdGenerator): Xml.Nodes =
    if nodes.isEmpty then Seq.empty
    else PageHeader.resolvedFragment(page, Xml.element(XmlElement.Span).setChildren(nodes), tipIds).getChildren
