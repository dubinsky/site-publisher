package org.podval.tools.publish.prose

import org.podval.tools.publish.layout.SiteLayout
import org.podval.tools.publish.util.Options

/** Column budget and whether each sentence starts a line. */
final case class ProseOptions(
  width: Int = ProseOptions.DefaultWidth,
  sentencePerLine: Boolean = SiteLayout.DEFAULT_SENTENCE_PER_LINE
)

object ProseOptions:
  val DefaultWidth: Int = SiteLayout.DEFAULT_PRETTY_PRINT_WIDTH

  /** `--width=N` and `--sentence-per-line`. A bad value is a message, not a write. */
  def from(options: Options): Either[String, ProseOptions] =
    width(options).flatMap: parsed =>
      sentencePerLine(options).map(sentences => ProseOptions(parsed, sentences))

  private def width(options: Options): Either[String, Int] =
    options.option("width") match
      case None => Right(DefaultWidth)
      case Some(value) => value.toIntOption.filter(_ >= 0).toRight("width")

  private def sentencePerLine(options: Options): Either[String, Boolean] =
    options.option("sentence-per-line") match
      case None => Right(SiteLayout.DEFAULT_SENTENCE_PER_LINE)
      case Some("true") => Right(true)
      case Some("false") => Right(false)
      case Some(_) => Left("sentence-per-line")
