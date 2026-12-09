package org.podval.tools.publish.page

import org.podval.tools.publish.markup.LanguageCode
import org.podval.tools.publish.prose.{FrontMatterFence, ProseFailure}
import org.podval.tools.publish.site.{Href, Path}
import org.podval.tools.publish.util.{Date, Icon, SchemaUtil, YamlBlank}
import zio.blocks.chunk.Chunk
import zio.blocks.schema.yaml.{Yaml, YamlCodec, YamlFormat, YamlReader, YamlTag, YamlWriter}
import zio.blocks.schema.{NameMapper, Schema}
import zio.blocks.typeid.TypeId
import java.nio.charset.CharacterCodingException
import scala.util.control.NonFatal

// `extraKeys`, `modifiedTime`, `absent`, and `permalinkError` are case-class fields so `equals` and `copy` keep them.
// They are not YAML fields. The codec spells record fields in kebab-case, and Obsidian writes `modified_time`.
final case class FrontMatter(
  fields: FrontMatter.Fields = FrontMatter.Fields(),
  extraKeys: Chunk[(Yaml, Yaml)] = Chunk.empty,
  modifiedTime: Option[Date] = None,
  absent: Boolean = false,
  permalinkError: Option[FrontMatter.PermalinkRead.Relative] = None
):
  export fields.{
    title, description, author, lang, tags, categories, aliases, permalink,
    post, postTitle, date, icon, iconStyle, tocDepth, chunk, chunkDepth, pdf, asset,
    bibliography, csl, citation
  }

  // Debug dump of the decoded fields plus stashed keys.
  // Omits default `false`, empty lists, and `citation: true`.
  // Author files are not rewritten here; pretty-print keeps the original fence.
  def write: String = if absent then "" else
    val entries: Chunk[(Yaml, Yaml)] = FrontMatter.knownEntries(fields) ++ extraKeys
    val body: String = if entries.isEmpty then "" else YamlWriter.write(Yaml.Mapping(entries)) + "\n"
    s"---\n$body---\n"

object FrontMatter:
  final case class Fields(
    title: Option[String] = None,
    description: Option[String] = None,
    author: Option[String] = None,
    lang: Option[LanguageCode] = None,
    tags: List[String] = List.empty,
    categories: List[String] = List.empty,
    aliases: List[String] = List.empty,
    permalink: Option[Path] = None,
    post: Boolean = false,
    postTitle: Option[String] = None,
    date: Option[Date] = None,
    // Note: not using nested `Icon` to avoid weird-looking JSON display of the property in Obsidian.
    icon: Option[String] = None,
    iconStyle: Option[Icon.Style] = None,
    tocDepth: Option[Int] = None,
    chunk: Boolean = false,
    chunkDepth: Option[Int] = None,
    pdf: Boolean = false,
    // Stand-alone sidecar only: copy the markup file as an asset (`Pages.forName`).
    asset: Boolean = false,
    bibliography: Option[String] = None,
    csl: Option[String] = None,
    // Notes only. `false` opts a note out. Other page kinds ignore it.
    citation: Boolean = true,
  )

  enum PermalinkRead:
    case Blank
    case Absolute(path: Path)
    case Relative(raw: String)

  def read(scalar: String): PermalinkRead =
    val trimmed: String = scalar.trim
    if trimmed.isEmpty then PermalinkRead.Blank
    else if Href.parse(trimmed).absolute then PermalinkRead.Absolute(Path.root.resolveAlias(trimmed))
    else PermalinkRead.Relative(trimmed)

  // Scalar, not the record `Schema.derived` would write for `Path`.
  // `read` is the only `Href.parse`, including if something else calls this codec.
  private def pathCodec: YamlCodec[Path] = new YamlCodec[Path]:
    def encodeValue(path: Path): Yaml = Yaml.Scalar(path.toString)

    def decodeValue(yaml: Yaml): Path = yaml match
      case Yaml.Scalar(value, _) =>
        read(value) match
          case PermalinkRead.Absolute(path) => path
          case PermalinkRead.Blank => error("blank permalink")
          case PermalinkRead.Relative(_) => error("relative permalink")
      case _ => error("Expected scalar value")

  val standAloneExtensions: Seq[String] = Seq("yaml", "yml")
  def isStandAloneExtension(extension: Option[String]): Boolean = extension.exists(standAloneExtensions.contains)

  val empty: FrontMatter = FrontMatter()

  val absent: FrontMatter = FrontMatter(absent = true)

  private val schema: Schema[Fields] = Schema.derived

  private val fieldNamesMangled: Set[String] = SchemaUtil.fieldNames(schema).map(NameMapper.KebabCase.apply)

  private val codec: YamlCodec[Fields] = schema
    .deriving(YamlFormat.deriver)
    .instance(TypeId.of[Date], Date.codec)
    .instance(TypeId.of[Icon.Style], Icon.Style.codec)
    .instance(TypeId.of[Path], pathCodec)
    .instance(TypeId.of[LanguageCode], LanguageCode.codec)
    .derive

  private def knownEntries(fields: Fields): Chunk[(Yaml, Yaml)] =
    codec.encodeValue(fields).asInstanceOf[Yaml.Mapping].entries.filterNot(isOmittedDefault)

  private def isOmittedDefault(entry: (Yaml, Yaml)): Boolean = entry match
    // Default is true. A later dump must not stamp `citation: true` onto every file.
    case (Yaml.Scalar("citation", _), Yaml.Scalar("true", Some(YamlTag.Bool))) => true
    case (Yaml.Scalar("citation", _), _) => false
    case (_, Yaml.Scalar("false", Some(YamlTag.Bool))) => true
    case (_, Yaml.Sequence(elements)) if elements.isEmpty => true
    case _ => false

  // `modified_time` cannot be a field: the codec would look for `modified-time`.
  private def modifiedTimeOf(extraKeys: Chunk[(Yaml, Yaml)]): Either[String, Option[Date]] =
    extraValue(extraKeys, "modified_time") match
      case Some(Yaml.Scalar(value, _)) => Date.parse(value).map(Some(_))
      case _ => Right(None)

  private def extraValue(extraKeys: Chunk[(Yaml, Yaml)], name: String): Option[Yaml] =
    extraKeys.collectFirst:
      case (Yaml.Scalar(key, _), value) if key == name => value

  def split(input: String): Either[ProseFailure, (Option[String], String)] =
    FrontMatterFence.scan(input) match
      case FrontMatterFence.Scan.Failed(failure) => Left(failure)
      case FrontMatterFence.Scan.NoFence => Right((None, input))
      case FrontMatterFence.Scan.Yaml(closed) =>
        val pad: Int = closed.interior.count(_ == '\n') + 2
        Right((Some(closed.interior), "\n" * pad + closed.body))

  enum Pass derives CanEqual:
    case Asset
    case BadUtf8
    case Format

  def passThrough(
    markup: Either[CharacterCodingException, String],
    sidecar: Option[Either[CharacterCodingException, String]]
  ): Pass = (markup, sidecar) match
    case (_, Some(Left(_))) => Pass.BadUtf8
    case (Left(_), _) => Pass.BadUtf8
    case (Right(markupText), Some(Right(sideText))) if isAssetPassThrough(markupText, Some(sideText)) =>
      Pass.Asset
    case _ => Pass.Format

  /** Sidecar `asset: true` and no internal front matter: copy the file, do not process it.
    * A directory `index` so marked stays a `DirectoryPage` (`passThrough`); write copies the file.
    * Internal `---` plus a sidecar stays markup so `AmbiguousFrontMatter` is reported when the file is read.
    */
  def isAssetPassThrough(markup: String, sidecar: Option[String]): Boolean =
    sidecar.exists(text => parse(Some(text)).toOption.exists(_.asset)) &&
      (split(markup) match
        case Right((None, _)) => true
        case _ => false)

  def parse(input: Option[String]): Either[String, FrontMatter] =
    input.fold(Right(absent)): input =>
      if input.isEmpty
      then Right(empty)
      else decode(input)

  private def takePermalink(yaml: Yaml): (Yaml, Option[PermalinkRead.Relative], Option[Path]) = yaml match
    case Yaml.Mapping(entries) =>
      val (kept, error, absolute) =
        entries.foldLeft((Chunk.empty[(Yaml, Yaml)], Option.empty[PermalinkRead.Relative], Option.empty[Path])):
          case ((acc, foundError, foundPath), (Yaml.Scalar("permalink", _), Yaml.Scalar(raw, _))) =>
            read(raw) match
              case PermalinkRead.Blank =>
                (acc, foundError, foundPath)
              case relative: PermalinkRead.Relative =>
                (acc, foundError.orElse(Some(relative)), foundPath)
              case PermalinkRead.Absolute(path) =>
                (acc, foundError, foundPath.orElse(Some(path)))
          case ((acc, foundError, foundPath), entry) =>
            (acc :+ entry, foundError, foundPath)
      (Yaml.Mapping(kept), error, absolute)
    case other =>
      (other, None, None)

  private def decode(input: String): Either[String, FrontMatter] =
    try
      // A relative scalar must not reach `YamlCodec[Path]`: that error is malformed front matter.
      val (yaml, permalinkError, absolute) = takePermalink(YamlBlank.nullBlankLang(YamlReader.read(input)))
      val decoded: Fields = codec.decodeValue(yaml)
      val fields: Fields = absolute.fold(decoded)(path => decoded.copy(permalink = Some(path)))
      val extraKeys: Chunk[(Yaml, Yaml)] = yaml match
        case Yaml.Mapping(entries) => entries.filter(_._1 match
          case Yaml.Scalar(key, _) => !fieldNamesMangled.contains(key)
          case _ => true
        )
        case _ => Chunk.empty
      modifiedTimeOf(extraKeys).map: modifiedTime =>
        FrontMatter(fields, extraKeys, modifiedTime, permalinkError = permalinkError)
    catch
      case error: Throwable if NonFatal(error) =>
        Left(Option(error.getMessage).getOrElse(error.getClass.getName))
