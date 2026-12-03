package org.podval.tools.publish.site

import org.podval.metadata.Language

final case class FileName(stem: String, reading: Boolean, base: String, lang: Option[String])
    derives CanEqual

object FileName:
  val readingSuffix: String = "+reg"

  /** `+reg` is not a language. A two-character tail is a suffix only when `Language.forDefaultName` knows it. */
  def apply(stem: String): FileName =
    if stem.endsWith(readingSuffix) then
      new FileName(stem, reading = true, base = stem, lang = None)
    else stem.takeRight(3) match
      case s"-$code" if Language.forDefaultName(code).isDefined =>
        new FileName(stem, reading = false, base = stem.dropRight(3), lang = Some(code))
      case _ =>
        new FileName(stem, reading = false, base = stem, lang = None)

  /** Stem the reading transcribes. `doc-ru+reg` is `doc-ru`, which may itself be a translation. */
  def withoutReading(stem: String): String =
    if stem.endsWith(readingSuffix) then stem.dropRight(readingSuffix.length) else stem
