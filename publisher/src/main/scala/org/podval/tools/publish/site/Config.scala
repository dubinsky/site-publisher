package org.podval.tools.publish.site

import org.podval.tools.publish.markup.{LanguageCode, TeiCalendar}
import org.podval.tools.publish.path.Path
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
  val image: Option[String] = None,
  val attribution: Option[Config.Attribution] = None,
  val license: Option[Config.License] = None,
  val googleAnalytics: Option[GoogleAnalyticsId] = None,
  val paginatePosts: Option[PositiveInt] = None,
  val headerPages: List[Path] = List.empty,
  val home: Option[Path] = None,
  val facsimilesUrl: Option[HttpUrl] = None,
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
    val excludePathPrefixes: List[ExcludePrefix] = List.empty
  )

  final class Search(
    val enabled: Boolean = false,
    val excludePathPrefixes: List[ExcludePrefix] = List.empty
  )

  /** Party to name when crediting the site. `domain` is a hostname in the same form as `Config.domain`.
    * Independent of `license`. */
  final class Attribution private[site] (
    val name: String,
    val domain: Option[Hostname] = None
  )

  object Attribution:
    private[site] def parse(name: String, domain: Option[String]): Either[String, Attribution] =
      required("attribution.name", name).flatMap: trimmed =>
        domain match
          case None => Right(Attribution(trimmed))
          case Some(raw) =>
            Hostname.parse("attribution.domain", raw).map(host => Attribution(trimmed, Some(host)))

  final class License private[site] (
    val name: String,
    val link: Option[HttpUrl] = None
  )

  object License:
    private[site] def parse(name: String, link: Option[String]): Either[String, License] =
      required("license.name", name).flatMap: trimmed =>
        link match
          case None => Right(License(trimmed))
          case Some(raw) =>
            HttpUrl.parse("license.link", raw).map(url => License(trimmed, Some(url)))

  final class Favicon private[site] (val href: Path, val mediaType: String)

  private final class AttributionYaml(
    val name: String,
    val domain: Option[String] = None
  )

  private final class LicenseYaml(
    val name: String,
    val link: Option[String] = None
  )

  private final class GraphYaml(
    val enabled: Boolean = false,
    val includeTransclusions: Boolean = true,
    val excludePathPrefixes: List[String] = List.empty
  )

  private final class SearchYaml(
    val enabled: Boolean = false,
    val excludePathPrefixes: List[String] = List.empty
  )

  // Timezone, calendar, hostnames, and the measurement id stay strings so a bad value is an `Either`,
  // not a throw inside `Schema.transform`.
  private final class Fields(
    val title: String,
    val description: String,
    val domain: String,
    val author: String,
    val email: String,
    val timezone: Option[String] = None,
    val lang: Option[String] = None,
    val favicon: Option[String] = None,
    val image: Option[String] = None,
    val attribution: Option[AttributionYaml] = None,
    val license: Option[LicenseYaml] = None,
    val googleAnalytics: Option[String] = None,
    val paginatePosts: Option[Int] = None,
    val headerPages: List[String] = List.empty,
    val home: Option[String] = None,
    val facsimilesUrl: Option[String] = None,
    val namedWindows: Boolean = false,
    val checkLinks: Boolean = false,
    val teiDefaultCalendar: Option[String] = None,
    val graph: GraphYaml = GraphYaml(),
    val search: SearchYaml = SearchYaml()
  )

  private object Fields:
    def from(config: Config): Fields = Fields(
      title = config.title,
      description = config.description,
      domain = config.domain.written,
      author = config.author,
      email = config.email,
      timezone = config.timezone.map(_.getId),
      lang = config.lang.map(_.authored),
      favicon = config.favicon.map(_.href.toString),
      image = config.image,
      attribution = config.attribution.map(attribution =>
        AttributionYaml(attribution.name, attribution.domain.map(_.written))
      ),
      license = config.license.map(license => LicenseYaml(license.name, license.link.map(_.written))),
      googleAnalytics = config.googleAnalytics.map(_.written),
      paginatePosts = config.paginatePosts.map(_.value),
      headerPages = config.headerPages.map(_.configSpelling),
      home = config.home.map(_.configSpelling),
      facsimilesUrl = config.facsimilesUrl.map(_.written),
      namedWindows = config.namedWindows,
      checkLinks = config.checkLinks,
      teiDefaultCalendar = config.teiDefaultCalendar.map(_.xmlId),
      graph = GraphYaml(
        enabled = config.graph.enabled,
        includeTransclusions = config.graph.includeTransclusions,
        excludePathPrefixes = config.graph.excludePathPrefixes.map(_.written)
      ),
      search = SearchYaml(
        enabled = config.search.enabled,
        excludePathPrefixes = config.search.excludePathPrefixes.map(_.written)
      )
    )

  private val schema: Schema[Fields] = Schema.derived

  private val codec: YamlCodec[Fields] = schema
    .deriving(YamlFormat.deriver)
    .derive

  def encodeToString(config: Config): String = codec.encodeToString(Fields.from(config))

  /** Decode `_site_config.yml`. An unknown key, including under `graph`, `search`, `attribution`, or
    * `license`, is an error.
    */
  def decode(input: String): Either[String, Config] =
    val yaml: Yaml = YamlReader.read(input)
    val unknown: List[String] = SchemaUtil.unknownKeys(yaml, schema)
    val decoded: Either[String, Fields] =
      if unknown.nonEmpty then Left(s"Unknown config keys: ${unknown.mkString(", ")}")
      else decodeFields(yaml)
    decoded.flatMap: fields =>
      for
        title <- required("title", fields.title)
        description <- required("description", fields.description)
        author <- required("author", fields.author)
        email <- required("email", fields.email)
        timezone <- parseOptional(fields.timezone)(zoneId)
        teiDefaultCalendar <- parseOptional(fields.teiDefaultCalendar)(calendar)
        lang <- parseOptional(fields.lang)(language)
        domain <- Hostname.parse("domain", fields.domain)
        attribution <- fields.attribution match
          case None => Right(None)
          case Some(raw) => Attribution.parse(raw.name, raw.domain).map(Some(_))
        license <- fields.license match
          case None => Right(None)
          case Some(raw) => License.parse(raw.name, raw.link).map(Some(_))
        googleAnalytics <- parseOptional(fields.googleAnalytics)(GoogleAnalyticsId.parse)
        favicon <- favicon(fields.favicon)
        image <- image(fields.image)
        home <- parseOptional(fields.home)(pagePath("home", _))
        headerPages <- traverse(fields.headerPages)(pagePath("header-pages entry", _))
        facsimilesUrl <- parseOptional(fields.facsimilesUrl)(HttpUrl.parse("facsimiles-url", _))
        graphPrefixes <- traverse(fields.graph.excludePathPrefixes)(ExcludePrefix.parse("graph.exclude-path-prefixes", _))
        searchPrefixes <- traverse(fields.search.excludePathPrefixes)(ExcludePrefix.parse("search.exclude-path-prefixes", _))
        paginatePosts <- fields.paginatePosts match
          case None => Right(None)
          case Some(n) => PositiveInt.parse("paginate-posts", n).map(Some(_))
      yield Config(
        title = title,
        description = description,
        domain = domain,
        author = author,
        email = email,
        timezone = timezone,
        lang = lang,
        favicon = favicon,
        image = image,
        attribution = attribution,
        license = license,
        googleAnalytics = googleAnalytics,
        paginatePosts = paginatePosts,
        headerPages = headerPages,
        home = home,
        facsimilesUrl = facsimilesUrl,
        namedWindows = fields.namedWindows,
        checkLinks = fields.checkLinks,
        teiDefaultCalendar = teiDefaultCalendar,
        graph = Graph(
          enabled = fields.graph.enabled,
          includeTransclusions = fields.graph.includeTransclusions,
          excludePathPrefixes = graphPrefixes
        ),
        search = Search(
          enabled = fields.search.enabled,
          excludePathPrefixes = searchPrefixes
        )
      )

  private def parseOptional[A](raw: Option[String])(parse: String => Either[String, A]): Either[String, Option[A]] =
    raw.fold[Either[String, Option[A]]](Right(None))(value => parse(value).map(Some(_)))

  private def traverse[A](values: List[String])(parse: String => Either[String, A]): Either[String, List[A]] =
    values.foldLeft[Either[String, List[A]]](Right(Nil)): (acc, raw) =>
      acc.flatMap(parsed => parse(raw).map(parsed :+ _))

  private def decodeFields(yaml: Yaml): Either[String, Fields] =
    try Right(codec.decodeValue(yaml))
    catch case error: YamlCodecError =>
      Left(Option(error.getMessage).getOrElse(error.getClass.getName))

  private def required(field: String, raw: String): Either[String, String] =
    val trimmed: String = raw.trim
    if trimmed.isEmpty then Left(s"$field is blank")
    else Right(trimmed)

  private def zoneId(raw: String): Either[String, ZoneId] =
    required("timezone", raw).flatMap: trimmed =>
      try Right(ZoneId.of(trimmed))
      catch case _: DateTimeException => Left(s"Unknown timezone '$trimmed'")

  private def calendar(raw: String): Either[String, TeiCalendar] =
    required("tei-default-calendar", raw).flatMap(TeiCalendar.parse)

  private def language(raw: String): Either[String, LanguageCode] =
    required("lang", raw).map(LanguageCode.parseToken)

  private def pagePath(field: String, raw: String): Either[String, Path] =
    required(field, raw).map(Path.fromHref)

  private def image(raw: Option[String]): Either[String, Option[String]] =
    raw.fold[Either[String, Option[String]]](Right(None)): value =>
      required("image", value).flatMap: trimmed =>
        if trimmed.contains("://") then HttpUrl.parse("image", trimmed).map(url => Some(url.written))
        else siteFile("image", trimmed).map(Some(_))

  private def siteFile(field: String, value: String): Either[String, String] =
    val segments: Option[Seq[String]] =
      if value.startsWith("//") then None
      else if value.contains('?') || value.contains('#') || value.contains('\\') then None
      else
        val body: String = if value.startsWith("/") then value.drop(1) else value
        val parts: Seq[String] = body.split("/", -1).toSeq
        val oneFile: Boolean =
          !parts.exists: segment =>
            segment.isEmpty ||
              segment == "." ||
              segment == ".." ||
              Strings.isDriveLetterSegment(segment)
        Option.when(oneFile)(parts)
    segments match
      case None => Left(s"$field is not a site file: $value")
      case Some(parts) =>
        Files.nameAndExtension(parts.last) match
          case (_, None) => Left(s"$field has no image suffix: $value")
          case (_, Some(extension)) =>
            Media.imageMediaType(extension) match
              case None => Left(s"$field is not an image: $value")
              case Some(_) => Right("/" + parts.mkString("/"))

  private def favicon(raw: Option[String]): Either[String, Option[Favicon]] =
    raw.fold[Either[String, Option[Favicon]]](Right(None)): value =>
      required("favicon", value).flatMap: trimmed =>
        val segments: Option[Seq[String]] =
          if trimmed.contains("://") || trimmed.startsWith("//") then None
          else if trimmed.contains('?') || trimmed.contains('#') || trimmed.contains('\\') then None
          else
            val body: String = if trimmed.startsWith("/") then trimmed.drop(1) else trimmed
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
          case None => Left(s"favicon is not a site file: $trimmed")
          case Some(parts) =>
            Files.nameAndExtension(parts.last) match
              case (_, None) => Left(s"favicon has no image suffix: $trimmed")
              case (_, Some(extension)) =>
                Media.imageMediaType(extension) match
                  case None => Left(s"favicon is not an image: $trimmed")
                  case Some(media) =>
                    Right(Some(Favicon(Path.fromHref("/" + parts.mkString("/")), media)))
