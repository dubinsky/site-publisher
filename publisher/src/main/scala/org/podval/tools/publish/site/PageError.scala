package org.podval.tools.publish.site

import org.podval.tools.publish.markup.PageErrorKind
import org.podval.tools.publish.path.Path

final case class PageError(
  sourcePath: Path,
  kind: PageErrorKind,
  detail: String,
  causeMessage: Option[String],
  failsBuild: Boolean = true
) derives CanEqual:
  /** The sentence `Throwable.getMessage` produced. Logging and `/errors.html` use this, not `toString`. */
  def message: String =
    causeMessage.fold(s"$kind: $detail ($sourcePath)")(cause => s"$kind: $detail ($sourcePath) $cause")
