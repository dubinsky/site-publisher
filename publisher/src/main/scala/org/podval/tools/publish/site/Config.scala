package org.podval.tools.publish.site

import org.podval.tools.publish.markup.TeiCalendar
import org.podval.tools.publish.util.SchemaUtil
import zio.blocks.schema.Schema
import zio.blocks.schema.yaml.{Yaml, YamlCodec, YamlCodecError, YamlFormat, YamlReader}
import java.net.{URI, URISyntaxException}
import java.time.{DateTimeException, ZoneId}

final class Config(
  val title: String,
  val description: String,
  val domain: String,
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

  /** Party to name when crediting the site. `domain` is a hostname in the same form as `Config.domain`.
    * Independent of `license`. */
  final class Attribution(
    val name: String,
    val domain: Option[String] = None
  )

  final class License(
    val name: String,
    val link: Option[String] = None
  )

  // Timezone and calendar stay strings so a bad value is an `Either`, not a throw inside `Schema.transform`.
  private final class Fields(
    val title: String,
    val description: String,
    val domain: String,
    val author: String,
    val email: String,
    val math: Boolean = false,
    val timezone: Option[String] = None,
    val lang: Option[String] = None,
    val favicon: Option[String] = None,
    val attribution: Option[Attribution] = None,
    val license: Option[License] = None,
    val googleAnalytics: Option[String] = None,
    val paginatePosts: Option[Int] = None,
    val headerPages: List[String] = List.empty,
    val home: Option[String] = None,
    val facsimilesUrl: Option[String] = None,
    val namedWindows: Boolean = false,
    val checkLinks: Boolean = false,
    val teiDefaultCalendar: Option[String] = None,
    val graph: Graph = Graph(),
    val search: Search = Search()
  )

  private val schema: Schema[Fields] = Schema.derived

  private val codec: YamlCodec[Fields] = schema
    .deriving(YamlFormat.deriver)
    .derive

  def encodeToString(config: Config): String = codec.encodeToString(Fields(
    title = config.title,
    description = config.description,
    domain = config.domain,
    author = config.author,
    email = config.email,
    math = config.math,
    timezone = config.timezone.map(_.getId),
    lang = config.lang,
    favicon = config.favicon,
    attribution = config.attribution,
    license = config.license,
    googleAnalytics = config.googleAnalytics,
    paginatePosts = config.paginatePosts,
    headerPages = config.headerPages,
    home = config.home,
    facsimilesUrl = config.facsimilesUrl,
    namedWindows = config.namedWindows,
    checkLinks = config.checkLinks,
    teiDefaultCalendar = config.teiDefaultCalendar.map(_.xmlId),
    graph = config.graph,
    search = config.search
  ))

  /** Decode `_site_config.yml`. An unknown key, including under `graph`, `search`, `attribution`, or
    * `license`, is an error.
    */
  def decode(input: String): Either[String, Config] =
    val yaml: Yaml = YamlReader.read(input)
    val unknown: List[String] = SchemaUtil.unknownKeys(yaml, schema)
    val decoded: Either[String, Fields] =
      if unknown.nonEmpty then Left(s"Unknown config keys: ${unknown.mkString(", ")}")
      else decodeFields(omitBlankCalendar(yaml))
    decoded.flatMap: fields =>
      for
        timezone <- fields.timezone.fold[Either[String, Option[ZoneId]]](Right(None))(raw =>
          zoneId(raw).map(Some(_))
        )
        teiDefaultCalendar <- fields.teiDefaultCalendar.fold[Either[String, Option[TeiCalendar]]](Right(None))(raw =>
          calendar(raw).map(Some(_))
        )
        _ <- domainError("domain", fields.domain).toLeft(())
        _ <- attributionError(fields.attribution).toLeft(())
        _ <- licenseError(fields.license).toLeft(())
      yield Config(
        title = fields.title,
        description = fields.description,
        domain = fields.domain,
        author = fields.author,
        email = fields.email,
        math = fields.math,
        timezone = timezone,
        lang = fields.lang,
        favicon = fields.favicon,
        attribution = fields.attribution,
        license = fields.license,
        googleAnalytics = fields.googleAnalytics,
        paginatePosts = fields.paginatePosts,
        headerPages = fields.headerPages,
        home = fields.home,
        facsimilesUrl = fields.facsimilesUrl,
        namedWindows = fields.namedWindows,
        checkLinks = fields.checkLinks,
        teiDefaultCalendar = teiDefaultCalendar,
        graph = fields.graph,
        search = fields.search
      )

  private def decodeFields(yaml: Yaml): Either[String, Fields] =
    try Right(codec.decodeValue(yaml))
    catch case error: YamlCodecError =>
      Left(Option(error.getMessage).getOrElse(error.getClass.getName))

  // Stock `Schema[ZoneId]` trims. A padded id must stay a decode error. The calendar name is trimmed.
  private def zoneId(raw: String): Either[String, ZoneId] =
    try Right(ZoneId.of(raw))
    catch case _: DateTimeException => Left(s"Unknown timezone '$raw'")

  private def calendar(raw: String): Either[String, TeiCalendar] =
    val name: String = raw.trim
    name match
      case "julian" => Right(TeiCalendar.Julian)
      case "gregorian" => Right(TeiCalendar.Gregorian)
      case other => Left(s"Unknown tei-default-calendar '$other' (expected julian or gregorian)")

  // A whitespace-only calendar is omitted. A blank timezone is left for `ZoneId.of`.
  private def omitBlankCalendar(yaml: Yaml): Yaml = yaml match
    case Yaml.Mapping(entries) =>
      Yaml.Mapping(entries.filterNot {
        case (Yaml.Scalar("tei-default-calendar", _), Yaml.Scalar(raw, _)) => raw.trim.isEmpty
        case _ => false
      })
    case other => other

  // A blank name is rejected here and trimmed at render. `domain` is a hostname, stored as written.
  private def attributionError(attribution: Option[Attribution]): Option[String] = attribution.flatMap: attribution =>
    if attribution.name.trim.isEmpty then Some("attribution.name is blank")
    else attribution.domain.flatMap(raw => domainError("attribution.domain", raw))

  private def domainError(field: String, raw: String): Option[String] =
    if raw.trim.isEmpty then Some(s"$field is blank")
    else if raw != raw.trim then Some(s"$field has surrounding space")
    else
      val parsed: Option[URI] =
        try Some(URI("https://" + raw))
        catch case _: URISyntaxException => None
      val host: String = parsed.flatMap(uri => Option(uri.getHost)).getOrElse("")
      val nothingElse: Boolean = parsed.exists: uri =>
        uri.getRawUserInfo == null &&
          uri.getPort == -1 &&
          (uri.getRawPath == null || uri.getRawPath.isEmpty) &&
          uri.getRawQuery == null &&
          uri.getRawFragment == null
      val ok: Boolean =
        nothingElse && host.equalsIgnoreCase(raw) && raw.contains('.')
      if ok then None else Some(s"$field is not a hostname")

  private def licenseError(license: Option[License]): Option[String] = license.flatMap: license =>
    if license.name.trim.isEmpty then Some("license.name is blank")
    else if license.link.exists(_.trim.isEmpty) then Some("license.link is blank")
    else None
