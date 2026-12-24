package org.podval.tools.publish.util

import org.podval.tools.publish.layout.SiteLayout
import org.podval.tools.publish.site.{Site, SiteOptions}
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level

final class SiteOptionsSpec extends AnyFunSuite:
  given CanEqual[Level, Level] = CanEqual.derived

  private def parsed(args: String*): SiteOptions =
    SiteOptions.forArgs(args.toArray) match
      case Right(options) => options
      case Left(message) => fail(message)

  private def rejected(args: String*): String =
    SiteOptions.forArgs(args.toArray) match
      case Left(message) => message
      case Right(_) => fail("expected a rejected command line")

  test("positional source directory and defaults") {
    val options: SiteOptions = parsed("/path/to/source")
    assert(options.sourceDirectoryPath == "/path/to/source")
    assert(options.targetDirectoryName == "_site")
    assert(options.targetDirectoryName == SiteLayout.DEFAULT_TARGET_DIRECTORY_NAME)
    assert(options.draftsDirectoryName.isEmpty)
    assert(!options.treatErrorsAsWarnings)
    assert(!options.production)
    assert(!options.serve)
    assert(options.logLevel == Level.INFO)
    assert(options.logLevel == Level.valueOf(SiteLayout.DEFAULT_LOG_LEVEL))
  }

  test("--name=value and boolean flags without a value") {
    val options: SiteOptions = parsed(
      "/src",
      "--target-directory-name=/abs/out",
      "--log-level=DEBUG",
      "--include-drafts",
      "--treat-errors-as-warnings",
      "--production",
      "--serve"
    )
    assert(options.sourceDirectoryPath == "/src")
    assert(options.targetDirectoryName == "/abs/out")
    assert(options.logLevel == Level.DEBUG)
    assert(options.draftsDirectoryName.contains("_drafts"))
    assert(options.treatErrorsAsWarnings)
    assert(options.production)
    assert(options.serve)
  }

  test("--include-drafts=false is off") {
    val options: SiteOptions = parsed("/src", "--include-drafts=false")
    assert(options.draftsDirectoryName.isEmpty)
  }

  test("--serve=false is off") {
    val options: SiteOptions = parsed("/src", "--serve=false")
    assert(!options.serve)
  }

  test("--pretty-print and --pretty-print=false") {
    val on: SiteOptions = parsed("/src", "--pretty-print")
    assert(on.prettyPrint)
    assert(!on.serve)
    val off: SiteOptions = parsed("/src", "--pretty-print=false")
    assert(!off.prettyPrint)
  }

  test("--pretty-print=yes is rejected") {
    assert(rejected("/src", "--pretty-print=yes") == "bad --pretty-print")
  }

  test("--pretty-print=True is on") {
    assert(parsed("/src", "--pretty-print=True").prettyPrint)
  }

  test("--log-level=loud is rejected") {
    assert(rejected("/src", "--log-level=loud") == "bad --log-level")
  }

  test("--sentence-per-line=TRUE is on") {
    assert(parsed("/src", "--sentence-per-line=TRUE").sentencePerLine)
  }

  test("--width=0 and --sentence-per-line=false") {
    val options: SiteOptions = parsed(
      "/src", "--width=0", "--sentence-per-line=false", "--pretty-print", "--serve"
    )
    assert(options.width == 0)
    assert(!options.sentencePerLine)
    assert(options.prettyPrint)
    assert(options.serve)
    val defaults: SiteOptions = parsed("/src")
    assert(defaults.width == 120)
    assert(defaults.width == SiteLayout.DEFAULT_PRETTY_PRINT_WIDTH)
    assert(defaults.sentencePerLine)
    assert(defaults.sentencePerLine == SiteLayout.DEFAULT_SENTENCE_PER_LINE)
  }

  test("a bad width is rejected") {
    assert(rejected("/src", "--width") == "bad --width")
  }

  test("a missing source directory is rejected") {
    assert(rejected() == "missing source directory")
    assert(rejected("--serve") == "missing source directory")
  }

  test("an extra positional argument is rejected") {
    assert(rejected("/src", "/other") == "unexpected argument: /other")
  }

  test("an unknown -- flag is rejected") {
    assert(rejected("/src", "--serv") == "unknown option --serv")
  }

  test("--pretty-print with --serve is rejected before a site is built") {
    val options: SiteOptions = parsed("/src", "--pretty-print", "--serve")
    val caught: IllegalArgumentException = intercept[IllegalArgumentException] {
      Site.rejectPrettyPrintWithServe(options)
    }
    assert(caught.getMessage.contains("--pretty-print"))
  }

  test("Options.option is None for an unknown name") {
    val raw: Options = Options(Array("/src", "--log-level=WARN"), "SITE_PUBLISHER")
    assert(raw.positional(0) == "/src")
    assert(raw.option("log-level").contains("WARN"))
    assert(raw.option("missing").isEmpty)
    assert(raw.booleanOption("production") == Right(false))
  }
