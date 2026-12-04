package org.podval.tools.publish.prose

object FrontMatterFence:
  enum FenceKind derives CanEqual:
    case Yaml
    case Toml

  final case class Fence(
    kind: FenceKind,
    rawPrefix: String,
    interior: String,
    body: String
  )

  enum FenceScan derives CanEqual:
    case Closed(fence: Fence)
    case UnclosedToml
    case Absent

  // Index 3, not 4: `---\n---\n` must close, and the interior keeps the opener's newline
  // so `count('\n') + 2` stays the old line padding.
  def fence(raw: String): FenceScan =
    val toml: Boolean = raw.startsWith("+++\n")
    val yaml: Boolean = raw.startsWith("---\n")
    if !toml && !yaml then FenceScan.Absent
    else
      val marker: String = if toml then "+++" else "---"
      val closer: String = s"\n$marker\n"
      raw.indexOf(closer, marker.length) match
        case -1 =>
          if toml then FenceScan.UnclosedToml else FenceScan.Absent
        case end =>
          val cut: Int = end + closer.length
          FenceScan.Closed(Fence(
            kind = if toml then FenceKind.Toml else FenceKind.Yaml,
            rawPrefix = raw.take(cut),
            interior = raw.substring(marker.length, end),
            body = raw.drop(cut)
          ))

  def withoutFence(source: String): Either[ProseFailure, (String, String)] =
    fence(source) match
      case FenceScan.UnclosedToml =>
        Left(ProseFailure.Malformed("unclosed-front-matter"))
      case FenceScan.Closed(fence) =>
        Right((fence.rawPrefix, fence.body))
      case FenceScan.Absent =>
        Right(("", source))
