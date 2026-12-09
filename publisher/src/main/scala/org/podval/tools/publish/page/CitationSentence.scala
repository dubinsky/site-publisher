package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.markup.{DocumentHeader, Messages}
import org.podval.tools.publish.site.Seo

object CitationSentence:
  /** Collection: address, visible title, credit, canonical URL.
    * TEI: archive path, credit, canonical URL, transcriber, translator.
    * A name page is the display name. A note is the title, then the YAML author last.
    * Neither copies an archive path.
    * Credit is the license name, then the edition title with the bare domain, then the party with its bare domain.
    * The page URL stays the address of the cited page. */
  def of(page: Page): String =
    given Language.Spec = page.site.languageSpec
    val parts: Seq[String] =
      if page.store.exists { case _: CollectionContent => true; case _: PlainStore => false } then
        Seq(
          Option(ArchivePath.collectionAddress(page)).filter(_.nonEmpty),
          ArchivePath.collectionVisibleTitle(page),
          CitationRecord.creditClause(page),
          Some(Seo.canonical(page))
        ).flatten
      else if page.doc.exists(_.publishesTei) then
        val header: Option[DocumentHeader] = page.doc.flatMap(_.documentHeader)
        val transcriber: Option[String] = header
          .map(_.transcribers)
          .map(PageHeader.plainText)
          .filter(_.nonEmpty)
          .map(names => Messages.text("meta.transcriber", "names" -> names))
        val translator: Option[String] = header
          .map(_.translators)
          .map(PageHeader.plainText)
          .filter(_.nonEmpty)
          .map(names => Messages.text("meta.translator", "names" -> names))
        Seq(
          Option(ArchivePath.addressLabel(page)).filter(_.nonEmpty),
          CitationRecord.creditClause(page),
          Some(Seo.canonical(page)),
          transcriber,
          translator
        ).flatten
      else
        val author: Option[String] = CitationRecord.citationAuthors(page).headOption
          .map(name => Messages.text("meta.author", "name" -> name))
        Seq(
          CitationRecord.citationTitle(page),
          CitationRecord.creditClause(page),
          Some(Seo.canonical(page)),
          author
        ).flatten
    if parts.isEmpty then "" else parts.mkString(". ") + "."
