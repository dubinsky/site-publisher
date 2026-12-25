package org.podval.tools.publish.site

import org.podval.metadata.Language
import org.podval.tools.publish.markup.{LanguageCode, TeiCalendar}
import org.podval.tools.publish.path.Path
import org.scalatest.funsuite.AnyFunSuite
import java.time.ZoneId

final class ConfigSpec extends AnyFunSuite:
  given CanEqual[ZoneId, ZoneId] = CanEqual.derived

  private def decode(yaml: String): Config =
    Config.decode(yaml) match
      case Left(message) => fail(message)
      case Right(config) => config

  private def reject(yaml: String): String =
    Config.decode(yaml) match
      case Left(message) => message
      case Right(_) => fail("expected an unknown config key")

  private def decodeError(yaml: String): String =
    Config.decode(yaml) match
      case Left(message) => message
      case Right(_) => fail("expected decode to fail")

  private val required: String =
    """title: T
      |description: D
      |domain: t.test
      |author: A
      |email: a@t.test
      |""".stripMargin

  test("facsimiles-url is optional") {
    assert(decode(required).facsimilesUrl.isEmpty)
  }

  test("required strings are trimmed and a blank required string is an error") {
    val padded: Config = decode(required.replace("title: T\n", "title: \"  Site  \"\n"))
    assert(padded.title == "Site")
    assert(SiteCredit.from(padded).title.contains("Site"))
    assert(decodeError(required.replace("title: T\n", "title: \"   \"\n")) == "title is blank")
    assert(decode(required.replace("description: D\n", "description: \"  Docs  \"\n")).description == "Docs")
    assert(decodeError(required.replace("description: D\n", "description: \"   \"\n")) == "description is blank")
    assert(decode(required.replace("author: A\n", "author: \"  Ada  \"\n")).author == "Ada")
    assert(decodeError(required.replace("author: A\n", "author: \"\"\n")) == "author is blank")
    assert(decode(required.replace("email: a@t.test\n", "email: \"  a@t.test  \"\n")).email == "a@t.test")
    assert(decodeError(required.replace("email: a@t.test\n", "email: \"   \"\n")) == "email is blank")
    val named: Config = decode(required + "attribution:\n  name: \"  Party  \"\n")
    assert(named.attribution.get.name == "Party")
    assert(SiteCredit.from(named).attributionName.contains("Party"))
  }

  test("facsimiles-url is trimmed and a blank value is an error") {
    val padded: Config = decode(required + "facsimiles-url: \"  https://cdn.example/facs/  \"\n")
    assert(padded.facsimilesUrl.exists(_.written == "https://cdn.example/facs/"))
    assert(decodeError(required + "facsimiles-url: \"   \"\n") == "facsimiles-url is blank")
    assert(decodeError(required + "facsimiles-url: \"\"\n") == "facsimiles-url is blank")
  }

  test("a blank google-analytics id is rejected and a padded id is trimmed") {
    assert(decode(required).googleAnalytics.isEmpty)
    assert(decodeError(required + "google-analytics: \"   \"\n") == "google-analytics is blank")
    assert(decodeError(required + "google-analytics: \"\"\n") == "google-analytics is blank")
    val padded: Config = decode(required + "google-analytics: \"  G-32JBCGFJ1T  \"\n")
    assert(padded.googleAnalytics.exists(_.written == "G-32JBCGFJ1T"))
    val yaml: String = Config.encodeToString(padded)
    assert(yaml.contains("G-32JBCGFJ1T"), yaml)
    assert(decode(yaml).googleAnalytics.exists(_.written == "G-32JBCGFJ1T"))
    val notId: String = "google-analytics is not a measurement id"
    assert(decodeError(required + "google-analytics: \"  G-XXXX  \"\n") == notId)
    assert(decodeError(required + "google-analytics: \"G-32jbcgfj1t\"\n") == notId)
    assert(decodeError(required + "google-analytics: \"G-32JBCGFJ1!\"\n") == notId)
  }

  test("facsimiles-url maps from kebab-case") {
    val config: Config = decode(
      required + "facsimiles-url: https://storage.googleapis.com/facsimiles.alter-rebbe.org/\n"
    )
    assert(config.facsimilesUrl.exists(_.written == "https://storage.googleapis.com/facsimiles.alter-rebbe.org/"))
  }

  test("facsimiles-url rejects a non-URL") {
    assert(decodeError(required + "facsimiles-url: \"not a url\"\n") ==
      "facsimiles-url is not an absolute http(s) URL: not a url")
    assert(decodeError(required + "facsimiles-url: /facs/\n") ==
      "facsimiles-url is not an absolute http(s) URL: /facs/")
    assert(decodeError(required + "facsimiles-url: facsimiles.test/bucket\n") ==
      "facsimiles-url is not an absolute http(s) URL: facsimiles.test/bucket")
    assert(decode(required + "facsimiles-url: https://facsimiles.test\n").facsimilesUrl.exists(
      _.written == "https://facsimiles.test"
    ))
    assert(decode(required + "facsimiles-url: https://facsimiles.test/\n").facsimilesUrl.exists(
      _.written == "https://facsimiles.test/"
    ))
  }

  test("blank home is rejected") {
    assert(decodeError(required + "home: \"\"\n") == "home is blank")
    assert(decodeError(required + "home: \"   \"\n") == "home is blank")
  }

  test("padded home is stored trimmed") {
    val config: Config = decode(required + "home: \"  about.html  \"\n")
    assert(config.home.contains(Path.fromHref("about.html")))
    val yaml: String = Config.encodeToString(config)
    assert(yaml.split('\n').contains("home: about.html"), yaml)
  }

  test("a blank header-pages entry is rejected") {
    assert(decodeError(required + "header-pages:\n  - \"\"\n") == "header-pages entry is blank")
    assert(decodeError(required + "header-pages:\n  - \"   \"\n") == "header-pages entry is blank")
    assert(decodeError(
      required +
        """header-pages:
          |  - posts
          |  - " "
          |""".stripMargin
    ) == "header-pages entry is blank")
  }

  test("header-pages stores trimmed entries") {
    val pages: List[Path] = decode(
      required +
        """header-pages:
          |  - about.html
          |  - " posts "
          |""".stripMargin
    ).headerPages
    assert(pages == List(Path.fromHref("about.html"), Path.fromHref("posts")))
    assert(decode(required).headerPages == Nil)
    assert(decode(required + "header-pages: []\n").headerPages == Nil)
  }

  test("tei-default-calendar is optional") {
    assert(decode(required).teiDefaultCalendar.isEmpty)
  }

  test("tei-default-calendar maps from kebab-case") {
    val config: Config = decode(required + "tei-default-calendar: julian\n")
    assert(config.teiDefaultCalendar.contains(TeiCalendar.Julian))
  }

  test("omitted timezone is none") {
    assert(decode(required).timezone.isEmpty)
  }

  test("timezone decodes a zone id") {
    val zone: ZoneId = ZoneId.of("America/New_York")
    assert(decode(required + "timezone: America/New_York\n").timezone.contains(zone))
  }

  test("unknown timezone quotes the scalar") {
    val message: String = decodeError(required + "timezone: Not/AZone\n")
    assert(message.contains("Unknown timezone 'Not/AZone'"), message)
  }

  test("a blank timezone is a decode error") {
    assert(decodeError(required + "timezone: \"\"\n") == "timezone is blank")
    assert(decodeError(required + "timezone: \"   \"\n") == "timezone is blank")
  }

  test("a padded timezone is stored trimmed") {
    val zone: ZoneId = ZoneId.of("UTC")
    assert(decode(required + "timezone: \" UTC \"\n").timezone.contains(zone))
  }

  test("padded tei-default-calendar trims") {
    val julian: Config = decode(required + "tei-default-calendar: \" julian \"\n")
    val gregorian: Config = decode(required + "tei-default-calendar: \" gregorian \"\n")
    assert(julian.teiDefaultCalendar.contains(TeiCalendar.Julian))
    assert(gregorian.teiDefaultCalendar.contains(TeiCalendar.Gregorian))
  }

  test("unknown tei-default-calendar quotes the trimmed name") {
    val message: String = decodeError(required + "tei-default-calendar: \" hebrew \"\n")
    assert(message.contains("Unknown tei-default-calendar 'hebrew'"), message)
  }

  test("whitespace-only tei-default-calendar is an error") {
    assert(decodeError(required + "tei-default-calendar: \"   \"\n") == "tei-default-calendar is blank")
    assert(decodeError(required + "tei-default-calendar: \"\"\n") == "tei-default-calendar is blank")
  }

  test("lang Russian decodes to Known and encodes Russian") {
    val config: Config = decode(required + "lang: Russian\n")
    assert(config.lang.contains(LanguageCode.Known(Language.Russian, "Russian")))
    val yaml: String = Config.encodeToString(config)
    assert(yaml.split('\n').contains("lang: Russian"), yaml)
  }

  test("lang zz is Raw and encodes zz") {
    val config: Config = decode(required + "lang: zz\n")
    assert(config.lang.contains(LanguageCode.Raw("zz")))
    val yaml: String = Config.encodeToString(config)
    assert(yaml.contains("zz"), yaml)
  }

  test("whitespace-only lang is an error and omitted lang is none") {
    assert(decodeError(required + "lang: \"   \"\n") == "lang is blank")
    assert(decodeError(required + "lang: \"\"\n") == "lang is blank")
    assert(decode(required).lang.isEmpty)
  }

  test("padded lang is stored trimmed") {
    val config: Config = decode(required + "lang: \"  ru  \"\n")
    assert(config.lang.exists(_.authored == "ru"))
  }

  test("omitted favicon is none") {
    assert(decode(required).favicon.isEmpty)
  }

  test("favicon accepts both slashes, image types, a nested path, and case") {
    val cases: Seq[(String, String, String)] = Seq(
      ("favicon.ico", "/favicon.ico", "image/x-icon"),
      ("/favicon.ico", "/favicon.ico", "image/x-icon"),
      ("a.jpg", "/a.jpg", "image/jpeg"),
      ("a.jpeg", "/a.jpeg", "image/jpeg"),
      ("icon.svg", "/icon.svg", "image/svg+xml"),
      ("assets/icon.png", "/assets/icon.png", "image/png"),
      ("Assets/Fav.PNG", "/Assets/Fav.PNG", "image/png"),
      ("pic.gif", "/pic.gif", "image/gif"),
      ("pic.webp", "/pic.webp", "image/webp"),
      ("pic.avif", "/pic.avif", "image/avif"),
      ("\"%2e%2e/icon.png\"", "/%2e%2e/icon.png", "image/png")
    )
    cases.foreach: (raw, href, mediaType) =>
      val icon: Config.Favicon = decode(required + s"favicon: $raw\n").favicon.get
      assert(icon.href.toString == href, raw)
      assert(icon.mediaType == mediaType, raw)
  }

  test("padded favicon is stored trimmed") {
    val icon: Config.Favicon = decode(required + "favicon: \"  favicon.ico  \"\n").favicon.get
    assert(icon.href.toString == "/favicon.ico")
  }

  test("bad favicon values are rejected") {
    val cases: Seq[(String, String)] = Seq(
      ("\"\"", "favicon is blank"),
      ("\"   \"", "favicon is blank"),
      ("\"https://cdn.example/favicon.ico\"", "favicon is not a site file: https://cdn.example/favicon.ico"),
      ("\"//cdn.example/favicon.ico\"", "favicon is not a site file: //cdn.example/favicon.ico"),
      ("\"icon.png?v=1\"", "favicon is not a site file: icon.png?v=1"),
      ("\"icon.png#frag\"", "favicon is not a site file: icon.png#frag"),
      ("\"assets\\\\icon.png\"", "favicon is not a site file: assets\\icon.png"),
      ("a//b.png", "favicon is not a site file: a//b.png"),
      ("\"assets/icon.png/\"", "favicon is not a site file: assets/icon.png/"),
      ("\"./icon.png\"", "favicon is not a site file: ./icon.png"),
      ("\"../icon.png\"", "favicon is not a site file: ../icon.png"),
      ("\"dir/./icon.png\"", "favicon is not a site file: dir/./icon.png"),
      ("\"dir/../icon.png\"", "favicon is not a site file: dir/../icon.png"),
      ("\"C:/favicon.ico\"", "favicon is not a site file: C:/favicon.ico"),
      ("\"C:favicon.ico\"", "favicon is not a site file: C:favicon.ico"),
      ("\".png\"", "favicon has no image suffix: .png"),
      ("\"name.\"", "favicon has no image suffix: name."),
      ("file.1", "favicon has no image suffix: file.1"),
      ("notes.txt", "favicon is not an image: notes.txt")
    )
    cases.foreach: (raw, expected) =>
      val message: String = decodeError(required + s"favicon: $raw\n")
      assert(message == expected, s"$raw -> $message")
  }

  test("encode writes the normalized favicon href") {
    val config: Config = decode(required + "favicon: favicon.ico\n")
    val yaml: String = Config.encodeToString(config)
    assert(yaml.contains("/favicon.ico"), yaml)
    assert(!yaml.contains("favicon: favicon.ico"), yaml)
    assert(!yaml.contains("image/x-icon"), yaml)
    val again: Config = decode(yaml)
    assert(again.favicon.get.href.toString == "/favicon.ico")
    assert(again.favicon.get.mediaType == "image/x-icon")
  }

  test("named-windows defaults to false") {
    assert(!decode(required).namedWindows)
  }

  test("named-windows maps from kebab-case") {
    assert(decode(required + "named-windows: true\n").namedWindows)
  }

  test("check-links defaults to false") {
    assert(!decode(required).checkLinks)
  }

  test("check-links maps from kebab-case") {
    assert(decode(required + "check-links: true\n").checkLinks)
  }

  test("apparatus is an unknown key") {
    val message: String = reject(required + "apparatus: true\n")
    assert(message.contains("Unknown config keys: apparatus"), message)
  }

  test("apparatus hidden is an unknown key") {
    val message: String = reject(required + "apparatus: hidden\n")
    assert(message.contains("Unknown config keys: apparatus"), message)
  }

  test("social is an unknown key") {
    val message: String = reject(
      required +
        """social:
          |  github: opentorah
          |  twitter: theopentorah
          |""".stripMargin
    )
    assert(message.contains("Unknown config keys: social"), message)
    assert(!message.contains("social."), message)
  }

  test("graph defaults to off") {
    val graph: Config.Graph = decode(required).graph
    assert(!graph.enabled)
    assert(graph.includeTransclusions)
    assert(graph.excludePathPrefixes.isEmpty)
  }

  test("unknown keys are rejected, including nested graph keys") {
    val message: String = reject(
      required +
        """facsimile-url: http://x
          |graph:
          |  mystery: days
          |""".stripMargin
    )
    assert(message.contains("facsimile-url"), message)
    assert(message.contains("graph.mystery"), message)
  }

  test("camelCase config keys are unknown") {
    val message: String = reject(required + "namedWindows: true\n")
    assert(message.contains("namedWindows"), message)
  }

  test("search defaults to off") {
    val search: Config.Search = decode(required).search
    assert(!search.enabled)
    assert(search.excludePathPrefixes.isEmpty)
  }

  test("search maps from kebab-case") {
    val search: Config.Search = decode(
      required +
        """search:
          |  enabled: true
          |  exclude-path-prefixes:
          |    - archive/skip
          |""".stripMargin
    ).search
    assert(search.enabled)
    assert(search.excludePathPrefixes.map(_.written) == List("archive/skip"))
    assert(search.excludePathPrefixes.map(_.segments) == List(Seq("archive", "skip")))
  }

  test("unknown search keys are rejected") {
    val message: String = reject(
      required +
        """search:
          |  mystery: days
          |""".stripMargin
    )
    assert(message.contains("search.mystery"), message)
  }

  test("search camelCase keys are unknown") {
    val message: String = reject(
      required +
        """search:
          |  excludePathPrefixes:
          |    - days
          |""".stripMargin
    )
    assert(message.contains("excludePathPrefixes"), message)
  }

  test("scalar search is rejected") {
    assert(Config.decode(required + "search: true\n").isLeft)
  }

  test("graph maps from kebab-case") {
    val graph: Config.Graph = decode(
      required +
        """graph:
          |  enabled: true
          |  include-transclusions: false
          |  exclude-path-prefixes:
          |    - days
          |""".stripMargin
    ).graph
    assert(graph.enabled)
    assert(!graph.includeTransclusions)
    assert(graph.excludePathPrefixes.map(_.written) == List("days"))
    assert(graph.excludePathPrefixes.map(_.segments) == List(Seq("days")))
  }

  test("a blank exclude prefix is rejected") {
    assert(decodeError(required + "graph:\n  exclude-path-prefixes:\n    - \"\"\n") ==
      "graph.exclude-path-prefixes entry is blank")
    assert(decodeError(required + "graph:\n  exclude-path-prefixes:\n    - \"   \"\n") ==
      "graph.exclude-path-prefixes entry is blank")
    assert(decodeError(required + "graph:\n  exclude-path-prefixes:\n    - \"///\"\n") ==
      "graph.exclude-path-prefixes entry is blank")
    assert(decodeError(required + "search:\n  exclude-path-prefixes:\n    - \"\"\n") ==
      "search.exclude-path-prefixes entry is blank")
    assert(decodeError(required + "search:\n  exclude-path-prefixes:\n    - \"   \"\n") ==
      "search.exclude-path-prefixes entry is blank")
    assert(decodeError(required + "search:\n  exclude-path-prefixes:\n    - \"///\"\n") ==
      "search.exclude-path-prefixes entry is blank")
    assert(decodeError(
      required +
        """graph:
          |  exclude-path-prefixes:
          |    - days
          |    - " "
          |""".stripMargin
    ) == "graph.exclude-path-prefixes entry is blank")
  }

  test("omitted license is none") {
    assert(decode(required).license.isEmpty)
    assert(decode(required).attribution.isEmpty)
  }

  test("attribution maps from kebab-case and does not require a license") {
    val attribution: Config.Attribution = decode(
      required +
        """attribution:
          |  name: the Open Torah Project
          |  domain: www.opentorah.org
          |""".stripMargin
    ).attribution.get
    assert(attribution.name == "the Open Torah Project")
    assert(attribution.domain.exists(_.written == "www.opentorah.org"))
  }

  test("license maps from kebab-case") {
    val license: Config.License = decode(
      required +
        """license:
          |  name: CC BY 4.0
          |  link: http://creativecommons.org/licenses/by/4.0/
          |""".stripMargin
    ).license.get
    assert(license.name == "CC BY 4.0")
    assert(license.link.exists(_.written == "http://creativecommons.org/licenses/by/4.0/"))
  }

  test("unknown license keys are rejected") {
    val message: String = reject(
      required +
        """license:
          |  name: CC
          |  mark: copyleft
          |""".stripMargin
    )
    assert(message.contains("license.mark"), message)
  }

  test("license-link is an unknown key") {
    val message: String = reject(required + "license-link: http://creativecommons.org/licenses/by-nc-nd/4.0/\n")
    assert(message.contains("license-link"), message)
  }

  test("scalar license is rejected") {
    assert(Config.decode(required + "license: CC by-nc-nd\n").isLeft)
  }

  test("license.holder is an unknown key") {
    val message: String = reject(
      required +
        """license:
          |  name: CC BY 4.0
          |  holder: the Open Torah Project
          |""".stripMargin
    )
    assert(message.contains("license.holder"), message)
  }

  test("blank attribution and license fields are rejected") {
    assert(decodeError(required + "attribution:\n  name: \"  \"\n") == "attribution.name is blank")
    assert(decodeError(required + "attribution:\n  name: Party\n  domain: \" \"\n") == "attribution.domain is blank")
    assert(decodeError(required + "license:\n  name: \"  \"\n") == "license.name is blank")
    assert(decodeError(required + "license:\n  name: CC\n  link: \" \"\n") == "license.link is blank")
  }

  test("license.link rejects a non-URL") {
    assert(decodeError(required + "license:\n  name: CC\n  link: /by/4.0/\n") ==
      "license.link is not an absolute http(s) URL: /by/4.0/")
    assert(decodeError(
      required + "license:\n  name: CC\n  link: creativecommons.org/licenses/by/4.0/\n"
    ) == "license.link is not an absolute http(s) URL: creativecommons.org/licenses/by/4.0/")
    val license: Config.License = decode(
      required +
        """license:
          |  name: CC BY 4.0
          |  link: https://creativecommons.org/licenses/by/4.0/
          |""".stripMargin
    ).license.get
    assert(license.link.exists(_.written == "https://creativecommons.org/licenses/by/4.0/"))
  }

  test("padded license.link is stored trimmed") {
    val license: Config.License = decode(
      required +
        """license:
          |  name: CC BY 4.0
          |  link: "  http://creativecommons.org/licenses/by/4.0/  "
          |""".stripMargin
    ).license.get
    assert(license.link.exists(_.written == "http://creativecommons.org/licenses/by/4.0/"))
  }

  test("empty license mapping is rejected") {
    assert(Config.decode(required + "license: {}\n").isLeft)
  }

  test("domain keeps the written capitalization") {
    val mixed: Config = decode(required.replace("domain: t.test\n", "domain: Fixture.Test\n"))
    val upper: Config = decode(required.replace("domain: t.test\n", "domain: WWW.Alter-Rebbe.ORG\n"))
    assert(mixed.domain.written == "Fixture.Test")
    assert(upper.domain.written == "WWW.Alter-Rebbe.ORG")
  }

  test("attribution.domain keeps the written capitalization") {
    val attribution: Config.Attribution = decode(
      required +
        """attribution:
          |  name: Party
          |  domain: WWW.Alter-Rebbe.ORG
          |""".stripMargin
    ).attribution.get
    assert(attribution.domain.exists(_.written == "WWW.Alter-Rebbe.ORG"))
  }

  test("encodeToString keeps the written capitalization") {
    val config: Config = decode(
      required.replace("domain: t.test\n", "domain: Fixture.Test\n") +
        """attribution:
          |  name: Party
          |  domain: WWW.Alter-Rebbe.ORG
          |""".stripMargin
    )
    val yaml: String = Config.encodeToString(config)
    assert(yaml.contains("Fixture.Test"), yaml)
    assert(yaml.contains("WWW.Alter-Rebbe.ORG"), yaml)
  }

  test("url is an unknown key") {
    val message: String = reject(required + "url: https://t.test\n")
    assert(message.contains("Unknown config keys: url"), message)
    assert(!message.contains("domain"), message)
  }

  test("attribution.url is an unknown key") {
    val message: String = reject(
      required +
        """attribution:
          |  name: Party
          |  url: www.opentorah.org
          |""".stripMargin
    )
    assert(message.contains("Unknown config keys: attribution.url"), message)
  }

  test("attribution.link is an unknown key") {
    val message: String = reject(
      required +
        """attribution:
          |  name: Party
          |  link: http://www.opentorah.org/
          |""".stripMargin
    )
    assert(message.contains("Unknown config keys: attribution.link"), message)
  }

  test("padded domain is stored trimmed") {
    val config: Config = decode(required.replace("domain: t.test\n", "domain: \"  fixture.test  \"\n"))
    assert(config.domain.written == "fixture.test")
  }

  test("domain rejects blank, space, and a non-hostname") {
    val cases: Seq[(String, String)] = Seq(
      ("\"\"", "domain is blank"),
      ("\"   \"", "domain is blank"),
      ("\"https://fixture.test\"", "domain is not a hostname"),
      ("\"http://fixture.test\"", "domain is not a hostname"),
      ("\"fixture.test:443\"", "domain is not a hostname"),
      ("\"user@fixture.test\"", "domain is not a hostname"),
      ("\"fixture.test/path\"", "domain is not a hostname"),
      ("\"fixture.test?q=1\"", "domain is not a hostname"),
      ("\"fixture.test#frag\"", "domain is not a hostname"),
      ("localhost", "domain is not a hostname"),
      ("\"münchen.de\"", "domain is not a hostname")
    )
    cases.foreach: (raw, expected) =>
      val message: String = decodeError(required.replace("domain: t.test\n", s"domain: $raw\n"))
      assert(message == expected, s"$raw -> $message")
  }

  test("attribution.domain rejects blank, space, and a non-hostname") {
    val cases: Seq[(String, String)] = Seq(
      ("\"\"", "attribution.domain is blank"),
      ("\"   \"", "attribution.domain is blank"),
      ("\"https://fixture.test\"", "attribution.domain is not a hostname"),
      ("\"http://fixture.test\"", "attribution.domain is not a hostname"),
      ("\"fixture.test:443\"", "attribution.domain is not a hostname"),
      ("\"user@fixture.test\"", "attribution.domain is not a hostname"),
      ("\"fixture.test/path\"", "attribution.domain is not a hostname"),
      ("\"fixture.test?q=1\"", "attribution.domain is not a hostname"),
      ("\"fixture.test#frag\"", "attribution.domain is not a hostname"),
      ("localhost", "attribution.domain is not a hostname"),
      ("\"münchen.de\"", "attribution.domain is not a hostname")
    )
    cases.foreach: (raw, expected) =>
      val message: String = decodeError(
        required +
          s"""attribution:
             |  name: Party
             |  domain: $raw
             |""".stripMargin
      )
      assert(message == expected, s"$raw -> $message")
  }

  test("paginate-posts below 1 is rejected and a missing key stays off") {
    val omitted: Config = decode(required)
    assert(omitted.paginatePosts.isEmpty)
    val omittedYaml: String = Config.encodeToString(omitted)
    assert(!omittedYaml.split('\n').exists(_.contains("paginate-posts")), omittedYaml)

    val nulled: Config = decode(required + "paginate-posts: null\n")
    assert(nulled.paginatePosts.isEmpty)
    val nulledYaml: String = Config.encodeToString(nulled)
    assert(!nulledYaml.split('\n').exists(_.contains("paginate-posts")), nulledYaml)

    val ten: Config = decode(required + "paginate-posts: 10\n")
    assert(ten.paginatePosts.map(_.value) == Some(10))
    val tenYaml: String = Config.encodeToString(ten)
    assert(tenYaml.split('\n').contains("paginate-posts: 10"), tenYaml)
    assert(decode(tenYaml).paginatePosts.map(_.value) == Some(10))

    assert(decode(required + "paginate-posts: 1\n").paginatePosts.map(_.value) == Some(1))
    assert(decode(required + "paginate-posts: \"10\"\n").paginatePosts.map(_.value) == Some(10))

    assert(decodeError(required + "paginate-posts: 0\n") == "paginate-posts must be at least 1: 0")
    assert(decodeError(required + "paginate-posts: -3\n") == "paginate-posts must be at least 1: -3")
    assert(decodeError(required + "paginate-posts: 1.5\n") == "Invalid int value: 1.5")
    assert(decodeError(required + "paginate-posts: ten\n") == "Invalid int value: ten")
  }
