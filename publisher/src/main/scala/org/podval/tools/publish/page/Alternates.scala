package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.markup.{LanguageCode, PageErrorKind}
import org.podval.tools.publish.path.{FileName, Path}
import org.podval.tools.publish.site.Site

/** Other readings of one page. Two inputs: a `{base}-{xx}` sibling, and a site-root language directory.
  * The original is neither. A lone suffix or directory file is not a cluster.
  */
object Alternates:
  final class Member(
    val page: MarkupPage,
    val code: String,
    val language: Option[Language] = None
  )

  final class Cluster(
    val original: Member,
    val others: Seq[Member]
  ):
    def members: Seq[Member] = original +: others

  final class Index(byPage: Map[MarkupPage, Cluster]):
    def cluster(page: Page): Option[Cluster] = page match
      case markup: MarkupPage => byPage.get(markup)
      case _ => None

    def others(page: Page): Seq[Member] =
      cluster(page).toSeq.flatMap(_.members.filterNot(_.page == page))

  object Index:
    val empty: Index = new Index(Map.empty)

  def autonym(language: Language): String =
    language.names.find(language.toSpec).map(_.name).getOrElse(language.name)

  /** Catalog autonym (`ru` → `русский`). An unknown code stays the code. */
  def autonym(code: LanguageCode): String = code match
    case LanguageCode.Known(language, _) => autonym(language)
    case LanguageCode.Raw(token) => token

  def autonym(member: Member): String =
    member.language.fold(member.code)(autonym)

  /** Catalog language from `FileName`. An unknown pair is not a suffix. */
  def suffixLanguage(source: Path): Option[LanguageCode] =
    FileName(source.fileName).lang.map(LanguageCode.catalog)

  def suffixCode(source: Path): Option[String] =
    suffixLanguage(source).map(_.code)

  /** First segment, and only when it is a catalog code (`en`, not `English`, not `zz`).
    * A later door guard belongs here: if the first segment is a door, return `None` before
    * `forDefaultName`. A door must not call `alternateDirectoryLanguage`, `isDirectorySibling`, or
    * `suffixCode` on the prefix; add another `orElse` in the `PageContent` cascade or a signal
    * in `reportLanguageAgreement`; enter `Alternates.build`; feed the prefix to
    * `FileName`; or reuse the name `directoryCode`.
    */
  def alternateDirectoryLanguage(source: Path): Option[Language] =
    source.path match
      case first +: rest if rest.nonEmpty => Language.forDefaultName(first)
      case _ => None

  /** After the scan, once every source page and its published path exist. */
  def build(site: Site): Index =
    val authored: Seq[(MarkupPage, Path)] = site.pages.pages.collect:
      case page: MarkupPage => page.sourcePath.map(source => (page, source))
    .flatten
    // Agreement is reported while reading. Do it before `throwIfErrors`.
    authored.foreach(_._1.lang)

    val suffixIndex: Map[(Seq[String], Option[String], String), Seq[(MarkupPage, Path)]] =
      authored
        .filter((_, other) => suffixCode(other).isDefined)
        .groupBy: (_, other) =>
          (other.path.init, other.extension, FileName(other.fileName).base)
    val directoryIndex: Map[(Seq[String], Option[String]), Seq[(MarkupPage, Path)]] =
      authored
        .filter((_, other) => alternateDirectoryLanguage(other).isDefined)
        .groupBy: (_, other) =>
          (other.path.drop(1), other.extension)

    val clusters: Seq[Cluster] = authored.flatMap: (original, source) =>
      if suffixCode(source).isDefined || alternateDirectoryLanguage(source).isDefined then None
      else
        val suffixes: Seq[(MarkupPage, Path)] =
          suffixIndex.getOrElse((source.path.init, source.extension, source.fileName), Seq.empty)
            .filter((_, other) => isSuffixSibling(source, other))
        val directories: Seq[(MarkupPage, Path)] =
          directoryIndex.getOrElse((source.path, source.extension), Seq.empty)
            .filter((_, other) => isDirectorySibling(source, other))
        val tagged: Seq[(MarkupPage, String, Option[Language])] =
          suffixes.flatMap: (page, other) =>
            FileName(other.fileName).lang.map(language => (page, language.name, Some(language)))
          ++ directories.flatMap: (page, other) =>
            alternateDirectoryLanguage(other).map(language => (page, language.name, Some(language)))
        val collapsed: Seq[Member] = dedupe(site, tagged.distinctBy(_._1))
        val (clashes: Seq[Member], kept: Seq[Member]) = collapsed.partition(_.code == original.lang)
        reportCodeClash(site, original, clashes)
        val originalLanguage: Option[Language] = original.languageCode match
          case LanguageCode.Known(language, _) => Some(language)
          case LanguageCode.Raw(_) => None
        Option.when(kept.nonEmpty)(new Cluster(new Member(original, original.lang, originalLanguage), kept))

    new Index(clusters.flatMap(cluster => cluster.members.map(_.page -> cluster)).toMap)

  private def isSuffixSibling(original: Path, other: Path): Boolean =
    other.extension == original.extension &&
      other.path.init == original.path.init &&
      {
        val parsed: FileName = FileName(other.fileName)
        parsed.lang.isDefined && parsed.base == original.fileName
      }

  /** `en/notes/about.md` matches `notes/about.md`. `col/en/001.xml` does not: the code is not the first segment. */
  private def isDirectorySibling(original: Path, other: Path): Boolean =
    other.extension == original.extension &&
      alternateDirectoryLanguage(other).isDefined &&
      other.path.drop(1) == original.path

  /** Same code twice: error on each file. Keep the suffix sibling, else the first published path. */
  private def dedupe(site: Site, tagged: Seq[(MarkupPage, String, Option[Language])]): Seq[Member] =
    tagged.groupBy(_._2).toSeq.sortBy(_._1).map: (code, group) =>
      val pages: Seq[MarkupPage] = group.map(_._1)
      if pages.length > 1 then
        val listed: String = pages.flatMap(_.sourcePath).map(_.toString).mkString(", ")
        pages.foreach: page =>
          page.sourcePath.foreach: source =>
            site.error(source, PageErrorKind.FileName, s"Duplicate language $code: $listed")
      val kept: MarkupPage =
        if pages.length == 1 then pages.head
        else pages.find(page => page.sourcePath.exists(source => suffixCode(source).isDefined))
          .getOrElse(pages.minBy(_.publishedPath))
      val language: Option[Language] = group.find(_._1 == kept).flatMap(_._3)
      new Member(kept, code, language)

  private def reportCodeClash(site: Site, original: MarkupPage, clashes: Seq[Member]): Unit =
    clashes.foreach: member =>
      val listed: String = Seq(original.sourcePath, member.page.sourcePath).flatten.map(_.toString).mkString(", ")
      original.sourcePath.foreach: source =>
        site.error(source, PageErrorKind.FileName, s"Duplicate language ${member.code}: $listed")
      member.page.sourcePath.foreach: source =>
        site.error(source, PageErrorKind.FileName, s"Duplicate language ${member.code}: $listed")
