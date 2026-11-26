package org.podval.tools.publish.site

import org.scalatest.funsuite.AnyFunSuite

final class ConfigSpec extends AnyFunSuite:
  private def decode(yaml: String): Config =
    Config.decode(yaml) match
      case Left(error) => fail(error.getMessage)
      case Right(config) => config

  private def reject(yaml: String): String =
    Config.decode(yaml) match
      case Left(error) => error.getMessage
      case Right(_) => fail("expected an unknown config key")

  private val required: String =
    """title: T
      |description: D
      |url: http://t.test
      |author: A
      |email: a@t.test
      |""".stripMargin

  test("facsimiles-url is optional") {
    assert(decode(required).facsimilesUrl.isEmpty)
  }

  test("facsimiles-url maps from kebab-case") {
    val config: Config = decode(
      required + "facsimiles-url: https://storage.googleapis.com/facsimiles.alter-rebbe.org/\n"
    )
    assert(config.facsimilesUrl.contains("https://storage.googleapis.com/facsimiles.alter-rebbe.org/"))
  }

  test("tei-default-calendar is optional") {
    assert(decode(required).teiDefaultCalendar.isEmpty)
  }

  test("tei-default-calendar maps from kebab-case") {
    val config: Config = decode(required + "tei-default-calendar: julian\n")
    assert(config.teiDefaultCalendar.contains("julian"))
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
    assert(search.excludePathPrefixes == List("archive/skip"))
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
    assert(graph.excludePathPrefixes == List("days"))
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
          |  link: http://www.opentorah.org/
          |""".stripMargin
    ).attribution.get
    assert(attribution.name == "the Open Torah Project")
    assert(attribution.link.contains("http://www.opentorah.org/"))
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
    assert(license.link.contains("http://creativecommons.org/licenses/by/4.0/"))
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
    assert(Config.decode(required + "attribution:\n  name: \"  \"\n").isLeft)
    assert(Config.decode(required + "attribution:\n  name: Party\n  link: \" \"\n").isLeft)
    assert(Config.decode(required + "license:\n  name: \"  \"\n").isLeft)
    assert(Config.decode(required + "license:\n  name: CC\n  link: \" \"\n").isLeft)
  }

  test("empty license mapping is rejected") {
    assert(Config.decode(required + "license: {}\n").isLeft)
  }
