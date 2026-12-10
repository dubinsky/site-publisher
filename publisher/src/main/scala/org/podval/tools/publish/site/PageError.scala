package org.podval.tools.publish.site

import org.podval.tools.publish.markup.PageErrorKind
import org.podval.tools.publish.path.Path

final case class PageError(
  sourcePath: Path,
  kind: PageErrorKind,
  detail: String,
  causeMessage: Option[String]
) derives CanEqual:
  /** The sentence `Throwable.getMessage` produced. Logging and `/errors.html` use this, not `toString`. */
  def message: String =
    s"$kind: $detail ($sourcePath) ${causeMessage.getOrElse("")}"
