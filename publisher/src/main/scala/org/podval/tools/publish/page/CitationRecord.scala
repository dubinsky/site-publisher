package org.podval.tools.publish.page

import org.podval.tools.publish.markup.DocumentHeader
import org.podval.tools.publish.site.{Seo, SiteCredit}
import org.podval.xml.Xml

/** Highwire and `z:` values printed by `Seo`. Title, URL, note author, and archive path match the clipboard. */
private[publish] final case class CitationRecord(
  title: Option[String],
  url: Option[String],
  language: Option[String],
  publisher: Option[String],
  authors: Seq[String],
  date: Option[String],
  itemType: String,
  archiveLocation: Option[String]
)

private[publish] object CitationRecord:
  private[publish] def of(page: MarkupPage): CitationRecord =
    if page.store.exists { case _: CollectionContent => true; case _: PlainStore => false } then
      val address: String = ArchivePath.collectionAddress(page)
      val visible: Option[String] = ArchivePath.collectionVisibleTitle(page)
      CitationRecord(
        title = visible.orElse(Option(address).filter(_.nonEmpty)),
        url = Option(Seo.canonical(page)).filter(_.nonEmpty),
        language = Option(page.lang).filter(_.nonEmpty),
        publisher = editionParty(page),
        authors = Nil,
        date = None,
        itemType = "document",
        archiveLocation = Option(address).filter(_.nonEmpty)
      )
    else
      val tei: Boolean = page.doc.exists(_.publishesTei)
      CitationRecord(
        title = citationTitle(page),
        url = Option(Seo.canonical(page)).filter(_.nonEmpty),
        language = Option(page.lang).filter(_.nonEmpty),
        publisher = editionParty(page),
        authors = citationAuthors(page),
        date = citationDate(page),
        itemType = if tei then "document" else "webpage",
        archiveLocation = Option.when(tei)(ArchivePath.addressLabel(page)).filter(_.nonEmpty)
      )

  /** TEI title is the archive path, or the page title when that path is empty.
    * A name page and a note use the page title. */
  private[page] def citationTitle(page: Page): Option[String] =
    val chosen: String =
      if page.doc.exists(_.publishesTei) then
        val archive: String = ArchivePath.addressLabel(page)
        if archive.nonEmpty then archive else page.title
      else page.title
    Option(chosen).filter(_.trim.nonEmpty)

  private[page] def teiHeader(page: Page): Option[DocumentHeader] =
    page.doc.flatMap(_.documentHeader)

  /** TEI `titleStmt/author`, one name per element, document order. `?` stays.
    * A note is the YAML author. A name page has none. */
  private[page] def citationAuthors(page: Page): Seq[String] =
    teiHeader(page) match
      case Some(header) => header.authors.flatMap(nonEmptyText)
      case None if page.doc.exists(_.asMarkup.isDefined) =>
        page match
          case markup: MarkupPage => markup.author.map(_.trim).filter(_.nonEmpty).toSeq
          case _ => Seq.empty
      case None => Seq.empty

  /** TEI date is `creation/date/@when` only. A note uses a front-matter date. A name page has none. */
  private def citationDate(page: MarkupPage): Option[String] =
    teiHeader(page) match
      case Some(header) => header.citationWhen
      case None if page.doc.exists(_.entityKind.isDefined) => None
      case None => page.frontMatter.date.map(_.toString).filter(_.nonEmpty)

  /** Edition title, then the attribution party. License is not included. */
  private def editionParty(page: Page): Option[String] =
    val credit: SiteCredit = page.site.credit
    val parts: Seq[String] = credit.title.toSeq ++ credit.attributionName.toSeq
    Option.when(parts.nonEmpty)(parts.mkString(", "))

  /** License name, then the edition with the bare domain, then the party with its bare domain.
    * Any may be absent. */
  private[page] def creditClause(page: Page): Option[String] =
    val credit: SiteCredit = page.site.credit
    val title: Option[String] =
      credit.title.map(name => withUrl(name, Some(page.site.domain.written)))
    val party: Option[String] =
      credit.attributionName.map(name => withUrl(name, credit.attributionDomain.map(_.written)))
    val parts: Seq[String] = credit.licenseName.toSeq ++ title.toSeq ++ party.toSeq
    Option.when(parts.nonEmpty)(parts.mkString(", "))

  /** The page URL is a separate clause. This is the address of the named thing. */
  private def withUrl(name: String, url: Option[String]): String =
    url.filter(_.nonEmpty).fold(name)(link => s"$name ($link)")

  private def nonEmptyText(element: Xml.Element): Option[String] =
    Option(element.getText).map(_.trim).filter(_.nonEmpty)
