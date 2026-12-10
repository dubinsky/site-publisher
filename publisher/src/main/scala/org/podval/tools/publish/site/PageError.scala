package org.podval.tools.publish.site

import org.podval.tools.publish.markup.PageErrorKind
import org.podval.tools.publish.path.Path

final class PageError(
  val sourcePath: Path,
  val kind: PageErrorKind,
  val detail: String,
  cause: Option[Throwable]
) extends Throwable(
  s"$kind: $detail ($sourcePath) ${cause.map(_.getMessage).getOrElse("")}",
  cause.orNull
)
