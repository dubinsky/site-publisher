package org.podval.tools.publish.site

import org.podval.tools.publish.markup.{LanguageCode, TeiCalendar}
import org.podval.tools.publish.util.{Files, Media, SchemaUtil, Strings}
import zio.blocks.schema.Schema
import zio.blocks.schema.yaml.{Yaml, YamlCodec, YamlCodecError, YamlFormat, YamlReader}
import zio.blocks.typeid.TypeId
import java.time.{DateTimeException, ZoneId}

final class Config private (
  val title: String,
  val description: String,
  val domain: Hostname,
  val author: String,
  val email: String,
  val timezone: Option[ZoneId] = None,
  val lang: Option[LanguageCode] = None,
  val favicon: Option[Config.Favicon] = None,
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
    val domain: Option[Hostname] = None
  )

  final class License(
    val name: String,
    val link: Option[String] = None
  )

  final class Favicon private[site] (val href: String, val mediaType: String)

  private final class AttributionYaml(
    val name: String,
    val domain: Option[String] = None
  )

  // Timezone, calendar, and hostnames stay strings so a bad value is an `Either`,
  // not a throw inside `Schema.transform`.
  private final class Fields(
    val title: String,
    val description: String,
    val domain: String,
    val author: String,
    val email: String,
    val timezone: Option[String] = None,
    val lang: Option[LanguageCode] = None,
    val favicon: Option[String] = None,
    val attribution: Option[AttributionYaml] = None,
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
    .instance(TypeId.of[LanguageCode], LanguageCode.codec)
    .derive

  def encodeToString(config: Config): String = codec.encodeToString(Fields(
    title = config.title,
    description = config.description,
    domain = config.domain.written,
    author = config.author,
    email = config.email,
    timezone = config.timezone.map(_.getId),
    lang = config.lang,
    favicon = config.favicon.map(_.href),
    attribution = config.attribution.map(attribution =>
      AttributionYaml(attribution.name, attribution.domain.map(_.written))
    ),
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
      else decodeFields(nullBlankLang(omitBlankCalendar(yaml)))
    decoded.flatMap: fields =>
      for
        timezone <- fields.timezone.fold[Either[String, Option[ZoneId]]](Right(None))(raw =>
          zoneId(raw).map(Some(_))
        )
        teiDefaultCalendar <- fields.teiDefaultCalendar.fold[Either[String, Option[TeiCalendar]]](Right(None))(raw =>
          TeiCalendar.parse(raw).map(Some(_))
        )
        domain <- Hostname.parse("domain", fields.domain)
        attribution <- attributionError(fields.attribution)
        _ <- licenseError(fields.license).toLeft(())
        googleAnalytics <- googleAnalyticsId(fields.googleAnalytics)
        favicon <- favicon(fields.favicon)
      yield Config(
        title = fields.title.trim,
        description = fields.description,
        domain = domain,
        author = fields.author,
        email = fields.email,
        timezone = timezone,
        lang = fields.lang,
        favicon = favicon,
        attribution = attribution,
        license = fields.license,
        googleAnalytics = googleAnalytics,
        paginatePosts = fields.paginatePosts,
        headerPages = fields.headerPages,
        home = fields.home,
        facsimilesUrl = fields.facsimilesUrl.map(_.trim).filter(_.nonEmpty),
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

  // A whitespace-only calendar is omitted. A blank timezone is left for `ZoneId.of`.
  private def omitBlankCalendar(yaml: Yaml): Yaml = yaml match
    case Yaml.Mapping(entries) =>
      Yaml.Mapping(entries.filterNot {
        case (Yaml.Scalar("tei-default-calendar", _), Yaml.Scalar(raw, _)) => raw.trim.isEmpty
        case _ => false
      })
    case other => other

  // See `FrontMatter.absentBlankScalars`.
  private def nullBlankLang(yaml: Yaml): Yaml = yaml match
    case Yaml.Mapping(entries) =>
      Yaml.Mapping(entries.map {
        case (key @ Yaml.Scalar("lang", _), Yaml.Scalar(raw, _)) if raw.trim.isEmpty =>
          (key, Yaml.NullValue)
        case entry => entry
      })
    case other => other

  // A blank name is rejected here and trimmed at render. `domain` is a hostname, stored as written.
  private def attributionError(raw: Option[AttributionYaml]): Either[String, Option[Attribution]] =
    raw.fold(Right(None)): attribution =>
      if attribution.name.trim.isEmpty then Left("attribution.name is blank")
      else attribution.domain match
        case None => Right(Some(Attribution(attribution.name)))
        case Some(domain) =>
          Hostname.parse("attribution.domain", domain).map(host => Some(Attribution(attribution.name, Some(host))))

  private def favicon(raw: Option[String]): Either[String, Option[Favicon]] =
    raw.fold[Either[String, Option[Favicon]]](Right(None)): value =>
      if value.trim.isEmpty then Left("favicon is blank")
      else if value != value.trim then Left("favicon has surrounding space")
      else
        val segments: Option[Seq[String]] =
          if value.contains("://") || value.startsWith("//") then None
          else if value.contains('?') || value.contains('#') || value.contains('\\') then None
          else
            val body: String = if value.startsWith("/") then value.drop(1) else value
            // -1 keeps a trailing empty segment from a trailing slash.
            val parts: Seq[String] = body.split("/", -1).toSeq
            val oneFile: Boolean =
              !parts.exists: segment =>
                segment.isEmpty ||
                  segment == "." ||
                  segment == ".." ||
                  Strings.isDriveLetterSegment(segment)
            Option.when(oneFile)(parts)
        segments match
          case None => Left(s"favicon is not a site file: $value")
          case Some(parts) =>
            Files.nameAndExtension(parts.last) match
              case (_, None) => Left(s"favicon has no image suffix: $value")
              case (_, Some(extension)) =>
                val lower: String = extension.toLowerCase
                val mediaType: Option[String] =
                  if !Media.isImage(lower) then None
                  else lower match
                    case "jpg" | "jpeg" => Some("image/jpeg")
                    case "png" => Some("image/png")
                    case "gif" => Some("image/gif")
                    case "webp" => Some("image/webp")
                    case "svg" => Some("image/svg+xml")
                    case "ico" => Some("image/x-icon")
                    case _ => None
                mediaType match
                  case None => Left(s"favicon is not an image: $value")
                  case Some(media) => Right(Some(Favicon("/" + parts.mkString("/"), media)))

  private def googleAnalyticsId(raw: Option[String]): Either[String, Option[String]] =
    raw match
      case None => Right(None)
      case Some(value) =>
        val trimmed: String = value.trim
        if trimmed.isEmpty then Left("google-analytics is blank")
        else Right(Some(trimmed))

  private def licenseError(license: Option[License]): Option[String] = license.flatMap: license =>
    if license.name.trim.isEmpty then Some("license.name is blank")
    else if license.link.exists(_.trim.isEmpty) then Some("license.link is blank")
    else None
