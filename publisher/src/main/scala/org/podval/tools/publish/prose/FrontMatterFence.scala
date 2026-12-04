package org.podval.tools.publish.prose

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
