package org.podval.tools.publish.site

import org.podval.tools.publish.prose.ProseOptions
import org.podval.tools.publish.util.{Logging, Options}

final class SiteOptions(
  val sourceDirectoryPath: String,
  targetDirectoryNameOpt: Option[String] = None,
  includeDrafts: Boolean = false,
  val treatErrorsAsWarnings: Boolean = false,
  val production: Boolean = false,
  val serve: Boolean = false,
  logLevelOpt: Option[String] = None,
  val prettyPrint: Boolean = false,
  val width: Int = ProseOptions.DefaultWidth,
  val sentencePerLine: Boolean = true
):
  def targetDirectoryName: String = targetDirectoryNameOpt.getOrElse("_site")
  def draftsDirectoryName: Option[String] = Option.when(includeDrafts)("_drafts")
  def logLevel: String = logLevelOpt.getOrElse("INFO")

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
        case None => Right(None: Option[String])
        case Some(token) => Logging.parseLevel(token).map(_ => Some(token))
      )
    yield SiteOptions(
      sourceDirectoryPath = options.positional(0),
      targetDirectoryNameOpt = options.option("target-directory-name"),
      includeDrafts = includeDrafts,
      treatErrorsAsWarnings = treatErrorsAsWarnings,
      production = production,
      serve = serve,
      logLevelOpt = logLevel,
      prettyPrint = prettyPrint,
      width = prose.width,
      sentencePerLine = prose.sentencePerLine
    )
