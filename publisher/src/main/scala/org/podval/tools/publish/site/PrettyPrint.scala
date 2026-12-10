package org.podval.tools.publish.site

import org.podval.tools.publish.prose.{PrettyPrint as SourcePrettyPrint, ProseOptions}
import org.podval.tools.publish.util.{Files, Logging}
import org.slf4j.{Logger, LoggerFactory}
import java.io.File

object PrettyPrint:
  def run(options: SiteOptions): Unit =
    val sourceDirectory: File = File(options.sourceDirectoryPath).getAbsoluteFile
    Files.requireExists(sourceDirectory)
    Files.requireDirectory(sourceDirectory)
    val log: Logger = configureLog(options)
    val counts: SourcePrettyPrint.Counts = SourcePrettyPrint.walkDirectory(
      sourceDirectory,
      ProseOptions(options.width, options.sentencePerLine),
      includeDrafts = options.draftsDirectoryName.isDefined,
      log
    )
    log.info(counts.summary)

  private def configureLog(options: SiteOptions): Logger =
    Logging.configureLogBack(options.logLevel)
    LoggerFactory.getLogger(getClass)
