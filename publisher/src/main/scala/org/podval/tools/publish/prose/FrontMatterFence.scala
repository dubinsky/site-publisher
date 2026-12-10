package org.podval.tools.publish.prose

import org.podval.tools.publish.markup.FrontMatter
import java.nio.charset.CharacterCodingException

object FrontMatterFence:
  final case class Fence(
    rawPrefix: String,
    interior: String,
    body: String
  )

  enum Scan derives CanEqual:
    case Yaml(fence: Fence)
    case NoFence
    case Failed(failure: ProseFailure)

  // Index 3, not 4: `---\n---\n` must close, and the interior keeps the opener's newline
  // so `count('\n') + 2` stays the old line padding. A closer line may end at EOF.
  private[publish] def scan(raw: String): Scan =
    if raw.contains('\r') then Scan.Failed(ProseFailure.Crlf)
    else
      val toml: Boolean = raw.startsWith("+++\n")
      val yaml: Boolean = raw.startsWith("---\n")
      if !toml && !yaml then Scan.NoFence
      else
        val marker: String = if toml then "+++" else "---"
        close(raw, marker) match
          case None if toml =>
            Scan.Failed(ProseFailure.Malformed("unclosed-front-matter"))
          case None =>
            Scan.NoFence
          case Some(_) if toml =>
            Scan.Failed(ProseFailure.Malformed("toml-front-matter"))
          case Some(fence) =>
            Scan.Yaml(fence)

  def withoutFence(source: String): Either[ProseFailure, (String, String)] =
    scan(source) match
      case Scan.Failed(failure) => Left(failure)
      case Scan.NoFence => Right(("", source))
      case Scan.Yaml(fence) => Right((fence.rawPrefix, fence.body))

  private def close(raw: String, marker: String): Option[Fence] =
    val newlineCloser: String = s"\n$marker\n"
    val atNewline: Int = raw.indexOf(newlineCloser, marker.length)
    if atNewline >= 0 then Some(fenceAt(raw, marker, atNewline, newlineCloser.length))
    else
      val eofCloser: String = s"\n$marker"
      val end: Int = raw.length - eofCloser.length
      if end >= marker.length && raw.endsWith(eofCloser) then
        Some(fenceAt(raw, marker, end, eofCloser.length))
      else None

  private def fenceAt(raw: String, marker: String, end: Int, closerLength: Int): Fence =
    val cut: Int = end + closerLength
    Fence(
      rawPrefix = raw.take(cut),
      interior = raw.substring(marker.length, end),
      body = raw.drop(cut)
    )

  def split(input: String): Either[ProseFailure, (Option[String], String)] =
    scan(input) match
      case Scan.Failed(failure) => Left(failure)
      case Scan.NoFence => Right((None, input))
      case Scan.Yaml(closed) =>
        val pad: Int = closed.interior.count(_ == '\n') + 2
        Right((Some(closed.interior), "\n" * pad + closed.body))

  enum Pass derives CanEqual:
    case Asset
    case BadUtf8
    case Format

  def passThrough(
    markup: Either[CharacterCodingException, String],
    sidecar: Option[Either[CharacterCodingException, String]]
  ): Pass = (markup, sidecar) match
    case (_, Some(Left(_))) => Pass.BadUtf8
    case (Left(_), _) => Pass.BadUtf8
    case (Right(markupText), Some(Right(sideText))) =>
      // Sidecar `asset: true` and no internal front matter: copy the file, do not process it.
      // A directory `index` so marked stays a `DirectoryPage` (`passThrough`); write copies the file.
      // Internal `---` plus a sidecar stays markup so `AmbiguousFrontMatter` is reported when the file is read.
      val noInternalFence: Boolean = split(markupText) match
        case Right((None, _)) => true
        case _ => false
      if FrontMatter.parse(Some(sideText)).toOption.exists(_.asset) && noInternalFence then Pass.Asset
      else Pass.Format
    case _ => Pass.Format
