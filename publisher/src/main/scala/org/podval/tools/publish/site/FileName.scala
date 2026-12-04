package org.podval.tools.publish.site

import org.podval.metadata.Language

final case class FileName(
  stem: String,
  readingOf: Option[FileName],
  base: String,
  language: Option[Language]
) derives CanEqual:
  def reading: Boolean = readingOf.isDefined

  def transcribed: FileName = readingOf.getOrElse(this)

  /** Suffix of this file. None on a reading, even when the transcribed stem has one. */
  def lang: Option[Language] = if reading then None else language

object FileName:
  val readingSuffix: String = "+reg"

  // Generation is one thread. Do not key this on a path: the same stem is shared.
  private val byStem: scala.collection.mutable.Map[String, FileName] =
    scala.collection.mutable.Map.empty

  def apply(stem: String): FileName =
    byStem.getOrElseUpdate(stem, parse(stem))

  /** `+reg` is not a language. One suffix is stripped per call. A two-character tail is a language only when `Language.forDefaultName` knows it. */
  private def parse(stem: String): FileName =
    if stem.endsWith(readingSuffix) then
      val transcribed: FileName = FileName(stem.dropRight(readingSuffix.length))
      new FileName(stem, Some(transcribed), transcribed.base, None)
    else stem.takeRight(3) match
      case s"-$code" =>
        Language.forDefaultName(code) match
          case Some(language) => new FileName(stem, None, stem.dropRight(3), Some(language))
          case None => new FileName(stem, None, stem, None)
      case _ =>
        new FileName(stem, None, stem, None)
