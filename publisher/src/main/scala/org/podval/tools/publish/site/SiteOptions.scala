package org.podval.tools.publish.site

import org.podval.tools.publish.layout.SiteLayout
import org.podval.tools.publish.prose.ProseOptions
import org.podval.tools.publish.util.{Ignore, Logging, Options}
import org.slf4j.event.Level

final class SiteOptions(
  val sourceDirectoryPath: String,
  targetDirectoryNameOpt: Option[String] = None,
  includeDrafts: Boolean = false,
  val treatErrorsAsWarnings: Boolean = false,
  val production: Boolean = false,
  val serve: Boolean = false,
  val logLevel: Level = Level.valueOf(SiteLayout.DEFAULT_LOG_LEVEL),
  val prettyPrint: Boolean = false,
  val width: Int = ProseOptions.DefaultWidth,
  val sentencePerLine: Boolean = SiteLayout.DEFAULT_SENTENCE_PER_LINE
):
  def targetDirectoryName: String = targetDirectoryNameOpt.getOrElse(SiteLayout.DEFAULT_TARGET_DIRECTORY_NAME)
  def draftsDirectoryName: Option[String] = Option.when(includeDrafts)(Ignore.draftsDirectoryName)

object SiteOptions:
  private val knownOptions: Set[String] = Set(
    "include-drafts",
    "treat-errors-as-warnings",
    "production",
    "serve",
    "pretty-print",
    "log-level",
    "target-directory-name",
    "width",
    "sentence-per-line"
  )

  def forArgs(args: Array[String]): Either[String, SiteOptions] = forOptions(
    Options(args, environmentVariablesPrefix = "SITE_PUBLISHER")
  )

  def forOptions(options: Options): Either[String, SiteOptions] =
    options.unknown(knownOptions) match
      case Some(name) => Left(s"unknown option --$name")
      case None =>
        options.positionals match
          case Nil => Left("missing source directory")
          case source :: Nil => parse(options, source)
          case _ :: extra => Left(s"unexpected argument: ${extra.head}")

  private def parse(options: Options, sourceDirectoryPath: String): Either[String, SiteOptions] =
    for
      prose <- ProseOptions.from(options).left.map(flag => s"bad --$flag")
      includeDrafts <- options.booleanOption("include-drafts").left.map(flag => s"bad --$flag")
      treatErrorsAsWarnings <- options.booleanOption("treat-errors-as-warnings").left.map(flag => s"bad --$flag")
      production <- options.booleanOption("production").left.map(flag => s"bad --$flag")
      serve <- options.booleanOption("serve").left.map(flag => s"bad --$flag")
      prettyPrint <- options.booleanOption("pretty-print").left.map(flag => s"bad --$flag")
      logLevel <- (options.option("log-level") match
        case None => Right(Level.valueOf(SiteLayout.DEFAULT_LOG_LEVEL))
        case Some(token) => Logging.parseLevel(token)
      ).left.map(flag => s"bad --$flag")
    yield SiteOptions(
      sourceDirectoryPath = sourceDirectoryPath,
      targetDirectoryNameOpt = options.option("target-directory-name"),
      includeDrafts = includeDrafts,
      treatErrorsAsWarnings = treatErrorsAsWarnings,
      production = production,
      serve = serve,
      logLevel = logLevel,
      prettyPrint = prettyPrint,
      width = prose.width,
      sentencePerLine = prose.sentencePerLine
    )
