package org.podval.tools.publish.util

import org.podval.tools.publish.site.{Site, SiteOptions}
import org.scalatest.funsuite.AnyFunSuite

final class SiteOptionsSpec extends AnyFunSuite:
  test("positional source directory and defaults") {
    val options: SiteOptions = SiteOptions.forArgs(Array("/path/to/source"))
    assert(options.sourceDirectoryPath == "/path/to/source")
    assert(options.targetDirectoryName == "_site")
    assert(options.draftsDirectoryName.isEmpty)
    assert(!options.treatErrorsAsWarnings)
    assert(!options.production)
    assert(!options.serve)
    assert(options.logLevel == "INFO")
  }

  test("--name=value and boolean flags without a value") {
    val options: SiteOptions = SiteOptions.forArgs(Array(
      "/src",
      "--target-directory-name=/abs/out",
      "--log-level=DEBUG",
      "--include-drafts",
      "--treat-errors-as-warnings",
      "--production",
      "--serve"
    ))
    assert(options.sourceDirectoryPath == "/src")
    assert(options.targetDirectoryName == "/abs/out")
    assert(options.logLevel == "DEBUG")
    assert(options.draftsDirectoryName.contains("_drafts"))
    assert(options.treatErrorsAsWarnings)
    assert(options.production)
    assert(options.serve)
  }

  test("--include-drafts=false is off") {
    val options: SiteOptions = SiteOptions.forArgs(Array("/src", "--include-drafts=false"))
    assert(options.draftsDirectoryName.isEmpty)
  }

  test("--serve=false is off") {
    val options: SiteOptions = SiteOptions.forArgs(Array("/src", "--serve=false"))
    assert(!options.serve)
  }

  test("--pretty-print and --pretty-print=false") {
    val on: SiteOptions = SiteOptions.forArgs(Array("/src", "--pretty-print"))
    assert(on.prettyPrint)
    assert(!on.serve)
    val off: SiteOptions = SiteOptions.forArgs(Array("/src", "--pretty-print=false"))
    assert(!off.prettyPrint)
  }

  test("--width=0 and --sentence-per-line=false") {
    val options: SiteOptions = SiteOptions.forArgs(Array(
      "/src", "--width=0", "--sentence-per-line=false", "--pretty-print", "--serve"
    ))
    assert(options.width == 0)
    assert(!options.sentencePerLine)
    assert(options.prettyPrint)
    assert(options.serve)
    val defaults: SiteOptions = SiteOptions.forArgs(Array("/src"))
    assert(defaults.width == 120)
    assert(defaults.sentencePerLine)
  }

  test("a bad width is rejected") {
    val caught: IllegalArgumentException = intercept[IllegalArgumentException] {
      SiteOptions.forArgs(Array("/src", "--width"))
    }
    assert(caught.getMessage.contains("width"))
  }

  test("--pretty-print with --serve is rejected before a site is built") {
    val options: SiteOptions = SiteOptions.forArgs(Array("/src", "--pretty-print", "--serve"))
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
    assert(!raw.booleanOption("production"))
  }
