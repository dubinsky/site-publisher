package org.podval.tools.publish.site

import org.podval.tools.publish.markup.PageErrorKind
import org.podval.tools.publish.path.Path
import scala.collection.mutable

final class PageErrorLog(site: Site, treatErrorsAsWarnings: Boolean):
  private val errorsVar: mutable.ListBuffer[PageError] = mutable.ListBuffer.empty

  def entries: List[PageError] = errorsVar.toList

  def error(pageError: PageError): Unit =
    errorsVar += pageError
    if treatErrorsAsWarnings then site.log.warn(pageError.message)
    else site.log.error(pageError.message)

  def recorded(sourcePath: Path, kind: PageErrorKind): Boolean =
    errorsVar.exists(error => (error.kind eq kind) && error.sourcePath == sourcePath)

  def recorded(sourcePath: Path, kind: PageErrorKind, detail: String): Boolean =
    errorsVar.exists(error =>
      (error.kind eq kind) && error.sourcePath == sourcePath && error.detail == detail
    )

  def throwIfErrors(): Unit =
    if !treatErrorsAsWarnings && errorsVar.exists(_.failsBuild) then
      throw new IllegalStateException("There were errors")
