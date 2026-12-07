package org.podval.tools.publish.site

import org.podval.tools.publish.markup.{HtmlMarkup, Markup, StoreFile}
import java.io.File

final case class Path(
  path: Seq[String],
  extension: Option[String] = None
) derives CanEqual:
  def fileName: String = path.last

  override def equals(obj: Any): Boolean = obj.asInstanceOf[Matchable] match
    case that: Path => this.path == that.path && this.extension == that.extension
    case _ => false
    
  override def toString: String = path.mkString("/", "/", extensionString)

  def add(segment: String): Path = copy(path = path :+ segment)
  
  def extensionString: String = extension match
    case None => ""
    case Some(extension) => s".$extension"

  def withExtension(extension: String): Path =
    if this.extension.contains(extension)
    then this
    else this.copy(extension = Some(extension))

  def withoutHtml: Path =
    if this.extension.contains(HtmlMarkup.extension)
    then this.copy(extension = None)
    else this

  /** Public URL path. An `index.html` file is its directory, with a trailing slash.
    * `/index.html` is `/`. `/notes/index.html` is `/notes/`.
    * `archive-index.html` is a different file name and stays.
    */
  def publicPath: String =
    if path.nonEmpty && fileName == Path.indexSegment && extension.contains(HtmlMarkup.extension) then
      val directory: String = copy(path = indexedDirectory, extension = None).toString
      if directory.endsWith("/") then directory else s"$directory/"
    else toString
    
  def html: Path = withExtension(HtmlMarkup.extension)

  def file(directory: File): File = file(directory, path)
  
  @scala.annotation.tailrec
  private def file(directory: File, path: Seq[String]): File =
    if path.isEmpty then directory
    else if path.length == 1 then File(directory, path.head + extensionString)
    else file(File(directory, path.head), path.tail)

  def resolveAlias(alias: String): Path =
    resolveFrom(alias).withExtension(HtmlMarkup.extension)

  // Join a file href (`index.html`, `./x.html`, `/a/b.html`) to this page's directory.
  // Wiki names (`notes`, `book/book`) are not resolved here.
  def resolveFrom(href: String): Path =
    val parsed: Href = Href.parse(href)
    val base: Seq[String] = if parsed.absolute || path.isEmpty then Seq.empty else path.init
    Path(Path.normalize(base ++ parsed.segments), parsed.extension)

  def indexedDirectory: Seq[String] =
    if fileName == Path.indexSegment then path.init else path

  /** `file` is one file name. A slash does not reach here.
    * `selector` is an extra segment unless `indexedDirectory` already ends with it.
    */
  def resolveStoreFile(file: StoreFile, selector: Option[StoreFile]): Path =
    val extra: Path = Path.fromHref(file.name)
    val indexed: Seq[String] = indexedDirectory
    val prefix: Seq[String] = Path.selectorSegment(selector, indexed).toSeq
    Path(Path.normalize(indexed ++ prefix ++ extra.path), extra.extension)

object Path:
  /** Last segment of a directory page. Not a language and not a reading. */
  val indexSegment: String = "index"

  given Ordering[Path] = (left: Path, right: Path) =>
    Ordering.Implicits.seqOrdering[Seq, String].compare(left.path, right.path)

  /** Source-path prefix test shared by the graph and search. `archive` matches `archive/…`, not a published alias. */
  def excludedBy(prefixes: Seq[String], source: Path): Boolean =
    prefixes.exists(prefix => source.path.startsWith(excludePrefix(prefix)))

  // Not `fromHref`: that splits `my.topic` and strips `foo.yml`. Only a markup extension comes off.
  // `.` and `..` stay. This is not `Path.normalize`.
  private def excludePrefix(raw: String): Seq[String] =
    val parts: Seq[String] = raw.trim.split("/").toSeq.map(_.trim).filterNot(_.isEmpty)
    parts match
      case Seq() => Seq.empty
      case init :+ last =>
        val dot: Int = last.lastIndexOf('.')
        val name: String =
          if dot <= 0 then last
          else
            val ext: String = last.substring(dot + 1)
            if Markup.forExtension(ext.toLowerCase).isDefined then last.substring(0, dot) else last
        init :+ name

  val root: Path = new Path(Seq.empty, None)

  def apply(path: String*) = new Path(path, None)

  def fromHref(href: String): Path = Href.parse(href).path

  /** `selector` is a parsed `StoreFile`. Dropped only when its name is the last indexed segment. */
  def selectorSegment(selector: Option[StoreFile], indexed: Seq[String]): Option[String] =
    selector.map(_.name).filterNot(indexed.lastOption.contains)

  // Drop `.`; `..` pops a segment. Extra `..` at site root is ignored (does not escape).
  // PageResolver lives in `page` and resolves the same paths.
  private[publish] def normalize(segments: Seq[String]): Seq[String] =
    segments.foldLeft(List.empty[String]): (acc, seg) =>
      seg match
        case "." => acc
        case ".." => if acc.isEmpty then acc else acc.init
        case s => acc :+ s
