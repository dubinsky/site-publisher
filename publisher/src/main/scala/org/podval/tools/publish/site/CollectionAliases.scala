package org.podval.tools.publish.site

import org.podval.tools.publish.markup.HtmlMarkup
import org.podval.tools.publish.page.FacsimilePages
import org.podval.tools.publish.path.{FileName, Path}
import org.podval.tools.publish.util.{Files, Json}
import java.io.File

/** Alias prefix table for Cloudflare Worker / inspection.
  * Collection prefixes come from wrapped store `Alias`es (`StoreTree.aliasPages`);
  * entity-lists catalogs are an identity prefix (`name/` → `name/`). Prefix rewrites
  * match `Pages.findViaAlias`. `Pages.find` and `rewriteRequest` also try store-tree resolve. */
object CollectionAliases:
  val fileName: String = "collection-aliases.json"

  final class Entry(
    val from: Seq[String],
    val to: Option[Seq[String]],
    val index: Path
  )

  def entries(pages: Pages): Seq[Entry] =
    pages.collectionAliasEntries
      .sortBy(e => (-e.from.length, e.from.mkString("/")))

  /** Public URL spelling. Directory form when that URL will not 301 to another file.
    * `/col/sub/` rewrites to `/col/sub.html`, so that nested index stays the written file.
    */
  final case class Canonical(path: Path, directory: Boolean):
    def written: String = if directory then path.publicPath else path.toString

  def canonicalPath(path: Path, table: Seq[Entry]): Canonical =
    val written: String = path.toString
    val directory: String = path.publicPath
    Canonical(path, directory == written || stableDirectory(directory, table))

  private def stableDirectory(directory: String, table: Seq[Entry]): Boolean =
    rewrite(Path.fromHref(directory), table) match
      case None => true
      case Some(rewritten) => rewritten.publicPath == directory

  /** Public redirect target, matching the Worker `redirectTarget`.
    * A request that is already the public URL is not redirected.
    */
  def redirectTarget(pathname: String, table: Seq[Entry]): Option[String] =
    rewrite(Path.fromHref(pathname), table).flatMap: rewritten =>
      val written: String = rewritten.toString
      val directory: String = rewritten.publicPath
      val target: String =
        if directory != written && stableDirectory(directory, table) then directory else written
      Option.when(target != pathname)(target)

  def rewrite(request: Path, table: Seq[Entry]): Option[Path] =
    val segments: Seq[String] = request.path
    table
      .filter(e => segments.startsWith(e.from))
      .maxByOption(_.from.length)
      .flatMap: e =>
        val remainder: Seq[String] = segments.drop(e.from.length)
        val segs: Seq[String] = originalFacsimile(FacsimilePages.inboundRemainder(remainder).getOrElse(remainder))
        // Same rule as `Pages.findViaAlias`: `/search` is the page; `/search.json` is the index file.
        if segs.isEmpty then
          Option.when(request.extension.isEmpty || request.extension == e.index.extension)(e.index)
        // Prefix match stays on the raw request. Normalize only the joined target, as `Pages.findUnderAliased` does.
        else e.to.map: to =>
          Path(Path.normalize(to ++ segs), request.extension.orElse(Some(HtmlMarkup.extension)))

  def json(table: Seq[Entry]): String =
    Json.obj(Seq("aliases" -> Json.arr(table.map: e =>
      val indexExt: String = e.index.extension.map(Json.string).getOrElse("null")
      val toJson: String = e.to.fold("null")(path => Json.arr(path.map(Json.string)))
      Json.obj(Seq(
        "from" -> Json.arr(e.from.map(Json.string)),
        "to" -> toJson,
        "index" -> Json.obj(Seq(
          "path" -> Json.arr(e.index.path.map(Json.string)),
          "extension" -> indexExt
        ))
      ))
    ))) + "\n"

  def write(targetDirectory: File, pages: Pages): Unit =
    Files.write(File(targetDirectory, fileName), json(entries(pages)))

  private def originalFacsimile(remainder: Seq[String]): Seq[String] =
    remainder match
      case Seq(name, FacsimilePages.fileName) =>
        // `doc-ru+reg` serves the same viewer as `doc`. `+reg` is not a language.
        Seq(FileName(name).transcribed.base, FacsimilePages.fileName)
      case other => other
