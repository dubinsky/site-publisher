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
  def forArgs(args: Array[String]): Either[String, SiteOptions] = forOptions(
    Options(args, environmentVariablesPrefix = "SITE_PUBLISHER")
  )

  def forOptions(options: Options): Either[String, SiteOptions] =
    for
      prose <- ProseOptions.from(options)
      includeDrafts <- options.booleanOption("include-drafts")
      treatErrorsAsWarnings <- options.booleanOption("treat-errors-as-warnings")
      production <- options.booleanOption("production")
      serve <- options.booleanOption("serve")
      prettyPrint <- options.booleanOption("pretty-print")
      logLevel <- (options.option("log-level") match
        case None => Right(Level.valueOf(SiteLayout.DEFAULT_LOG_LEVEL))
        case Some(token) => Logging.parseLevel(token)
      )
    yield SiteOptions(
      sourceDirectoryPath = options.positional(0),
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
