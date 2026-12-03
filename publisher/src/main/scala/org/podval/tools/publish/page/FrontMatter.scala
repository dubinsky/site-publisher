package org.podval.tools.publish.page

import org.podval.tools.publish.markup.LanguageCode
import org.podval.tools.publish.site.{Href, Path}
import org.podval.tools.publish.util.{Date, Icon, SchemaUtil}
import zio.blocks.chunk.Chunk
import zio.blocks.schema.yaml.{Yaml, YamlCodec, YamlFormat, YamlReader, YamlTag, YamlWriter}
import zio.blocks.schema.{NameMapper, Schema}
import zio.blocks.typeid.TypeId
import scala.util.control.NonFatal

// `extraKeys`, `modifiedTime`, and `absent` are case-class fields so `equals` and `copy` keep them.
// They are not YAML fields: the codec spells record fields in kebab-case, and Obsidian writes `modified_time`.
final case class FrontMatter(
  fields: FrontMatter.Fields = FrontMatter.Fields(),
  extraKeys: Chunk[(Yaml, Yaml)] = Chunk.empty,
  modifiedTime: Option[Date] = None,
  absent: Boolean = false
):
  export fields.{
    title, description, author, lang, math, tags, categories, aliases, permalink,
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
    math: Boolean = false,
    tags: List[String] = List.empty,
    categories: List[String] = List.empty,
    aliases: List[String] = List.empty,
    permalink: Option[FrontMatter.Permalink] = None,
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

  enum Permalink derives CanEqual:
    case Absolute(path: Path)
    case Relative(raw: String)

  object Permalink:
    def codec: YamlCodec[Permalink] = new YamlCodec[Permalink]:
      def encodeValue(value: Permalink): Yaml = value match
        case Absolute(path) => Yaml.Scalar(path.toString)
        case Relative(raw) => Yaml.Scalar(raw)

      def decodeValue(yaml: Yaml): Permalink = yaml match
        case Yaml.Scalar(value, _) =>
          val raw: String = value.trim
          if raw.isEmpty then error("blank permalink")
          else if Href.parse(raw).absolute then Absolute(Path.root.resolveAlias(raw))
          else Relative(raw)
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
    .instance(TypeId.of[Permalink], Permalink.codec)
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

  enum FenceKind derives CanEqual:
    case Yaml
    case Toml

  final case class Fence(
    kind: FenceKind,
    rawPrefix: String,
    interior: String,
    body: String
  )

  enum FenceScan derives CanEqual:
    case Closed(fence: Fence)
    case UnclosedToml
    case Absent

  // Index 3, not 4: `---\n---\n` must close, and the interior keeps the opener's newline
  // so `count('\n') + 2` stays the old line padding.
  def fence(raw: String): FenceScan =
    val toml: Boolean = raw.startsWith("+++\n")
    val yaml: Boolean = raw.startsWith("---\n")
    if !toml && !yaml then FenceScan.Absent
    else
      val marker: String = if toml then "+++" else "---"
      val closer: String = s"\n$marker\n"
      raw.indexOf(closer, marker.length) match
        case -1 =>
          if toml then FenceScan.UnclosedToml else FenceScan.Absent
        case end =>
          val cut: Int = end + closer.length
          FenceScan.Closed(Fence(
            kind = if toml then FenceKind.Toml else FenceKind.Yaml,
            rawPrefix = raw.take(cut),
            interior = raw.substring(marker.length, end),
            body = raw.drop(cut)
          ))

  def split(input: String): (Option[String], String) = fence(input) match
    case FenceScan.Closed(closed) =>
      val pad: Int = closed.interior.count(_ == '\n') + 2
      (Some(closed.interior), "\n" * pad + closed.body)
    case FenceScan.UnclosedToml | FenceScan.Absent =>
      (None, input)

  def isAssetPassThrough(markup: String, sidecar: Option[String]): Boolean =
    sidecar.exists(text => parse(Some(text)).toOption.exists(_.asset)) && split(markup)._1.isEmpty

  def parse(input: Option[String]): Either[String, FrontMatter] =
    input.fold(Right(absent)): input =>
      if input.isEmpty
      then Right(empty)
      else decode(input)

  // A quoted blank is a scalar. Derived Option treats only null as absent.
  private def absentBlankScalars(yaml: Yaml): Yaml = yaml match
    case Yaml.Mapping(entries) =>
      Yaml.Mapping(entries.map:
        case (key @ Yaml.Scalar(name, _), Yaml.Scalar(raw, _))
          if (name == "lang" || name == "permalink") && raw.trim.isEmpty =>
          (key, Yaml.NullValue)
        case entry => entry
      )
    case other => other

  private def decode(input: String): Either[String, FrontMatter] =
    try
      val yaml: Yaml = absentBlankScalars(YamlReader.read(input))
      val fields: Fields = codec.decodeValue(yaml)
      val extraKeys: Chunk[(Yaml, Yaml)] = yaml match
        case Yaml.Mapping(entries) => entries.filter(_._1 match
          case Yaml.Scalar(key, _) => !fieldNamesMangled.contains(key)
          case _ => true
        )
        case _ => Chunk.empty
      modifiedTimeOf(extraKeys).map(modifiedTime => FrontMatter(fields, extraKeys, modifiedTime))
    catch
      case error: Throwable if NonFatal(error) =>
        Left(Option(error.getMessage).getOrElse(error.getClass.getName))
