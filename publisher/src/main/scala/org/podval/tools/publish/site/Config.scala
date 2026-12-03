package org.podval.tools.publish.site

import org.podval.tools.publish.markup.TeiCalendar
import org.podval.tools.publish.util.SchemaUtil
import zio.blocks.schema.Schema
import zio.blocks.schema.yaml.{Yaml, YamlCodec, YamlCodecError, YamlFormat, YamlReader}
import java.time.{DateTimeException, ZoneId}
import scala.util.control.NonFatal

final class Config(
  val title: String,
  val description: String,
  val url: String,
  val author: String,
  val email: String,
  val math: Boolean = false,
  val timezone: Option[ZoneId] = None,
  val lang: Option[String] = None,
  val favicon: Option[String] = None,
  val attribution: Option[Config.Attribution] = None,
  val license: Option[Config.License] = None,
  val googleAnalytics: Option[String] = None,
  val paginatePosts: Option[Int] = None,
  val headerPages: List[String] = List.empty,
  val home: Option[String] = None,
  val facsimilesUrl: Option[String] = None,
  val namedWindows: Boolean = false,
  val checkLinks: Boolean = false,
  val teiDefaultCalendar: Option[TeiCalendar] = None,
  val graph: Config.Graph = Config.Graph(),
  val search: Config.Search = Config.Search()
)

object Config:
  final class Graph(
    val enabled: Boolean = false,
    val includeTransclusions: Boolean = true,
    val excludePathPrefixes: List[String] = List.empty
  )

  final class Search(
    val enabled: Boolean = false,
    val excludePathPrefixes: List[String] = List.empty
  )

  /** Party to name when crediting the site. `url` is a site address in the same form as `Config.url`.
    * Independent of `license`. */
  final class Attribution(
    val name: String,
    val url: Option[String] = None
  )

  final class License(
    val name: String,
    val link: Option[String] = None
  )

  // Stock `Schema[ZoneId]` trims. A padded id must stay a decode error. The calendar name is trimmed.
  private given Schema[ZoneId] = Schema[String].transform(
    to = raw =>
      try ZoneId.of(raw)
      catch case _: DateTimeException =>
        throw IllegalArgumentException(s"Unknown timezone '$raw'")
    ,
    from = _.getId
  )

  private given Schema[TeiCalendar] = Schema[String].transform(
    to = raw =>
      val name: String = raw.trim
      name match
        case "julian" => TeiCalendar.Julian
        case "gregorian" => TeiCalendar.Gregorian
        case other =>
          throw IllegalArgumentException(
            s"Unknown tei-default-calendar '$other' (expected julian or gregorian)"
          )
    ,
    from = _.xmlId
  )

  private val schema: Schema[Config] = Schema.derived

  private val codec: YamlCodec[Config] = schema
    .deriving(YamlFormat.deriver)
    .derive

  def encodeToString(config: Config): String = codec.encodeToString(config)

  /** Decode `_site_config.yml`. An unknown key, including under `graph`, `search`, `attribution`, or
    * `license`, is an error.
    */
  def decode(input: String): Either[Throwable, Config] =
    try
      val yaml: Yaml = YamlReader.read(input)
      val unknown: List[String] = SchemaUtil.unknownKeys(yaml, schema)
      if unknown.nonEmpty then Left(IllegalArgumentException(s"Unknown config keys: ${unknown.mkString(", ")}"))
      else
        val config: Config = codec.decodeValue(omitBlankCalendar(yaml))
        configError(config) match
          case Some(message) => Left(IllegalArgumentException(message))
          case None => Right(config)
    catch
      case error: YamlCodecError =>
        Left(IllegalArgumentException(error.getMessage))
      case error: Throwable if NonFatal(error) => Left(error)

  // A whitespace-only calendar is omitted. A blank timezone is left for `ZoneId.of`.
  private def omitBlankCalendar(yaml: Yaml): Yaml = yaml match
    case Yaml.Mapping(entries) =>
      Yaml.Mapping(entries.filterNot {
        case (Yaml.Scalar("tei-default-calendar", _), Yaml.Scalar(raw, _)) => raw.trim.isEmpty
        case _ => false
      })
    case other => other

  // Trim is checked here and applied at render. The YAML text is left as written.
  private def configError(config: Config): Option[String] =
    attributionError(config).orElse(licenseError(config))

  private def attributionError(config: Config): Option[String] = config.attribution.flatMap: attribution =>
    if attribution.name.trim.isEmpty then Some("attribution.name is blank")
    else if attribution.url.exists(_.trim.isEmpty) then Some("attribution.url is blank")
    else None

  private def licenseError(config: Config): Option[String] = config.license.flatMap: license =>
    if license.name.trim.isEmpty then Some("license.name is blank")
    else if license.link.exists(_.trim.isEmpty) then Some("license.link is blank")
    else None
