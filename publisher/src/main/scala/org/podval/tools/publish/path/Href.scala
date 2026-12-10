package org.podval.tools.publish.path

import org.podval.tools.publish.util.{Files, Media}

final case class Href(
  absolute: Boolean,
  segments: Seq[String],
  name: String,
  extension: Option[String]
) derives CanEqual:
  def relativeFile: Boolean =
    !absolute && (segments.headOption.exists(_.startsWith(".")) || extension.contains(Path.htmlExtension))

  def asset: Boolean = extension.exists(Media.isAsset)

  def path: Path = Path(segments, extension)

  def findMode: PathMatch =
    if absolute || relativeFile then PathMatch.Full else PathMatch.Suffix

enum LinkTarget derives CanEqual:
  /** No host and no scheme. */
  case Site(href: Href)
  /** Host equals the site domain, ignoring case. */
  case SameHost(raw: String)
  /** A scheme, or a host that is not this site. */
  case OffSite(raw: String)
  /** `java.net.URI` threw `URISyntaxException`. */
  case Unparsed(href: Href)

  def internal: Boolean = this match
    case Site(_) | Unparsed(_) => true
    case SameHost(_) | OffSite(_) => false

enum PathMatch derives CanEqual:
  case Full
  case Suffix

object Href:
  // Trim and drop empty segments. `.` and `..` stay; `Path.normalize` resolves them later.
  def parse(raw: String): Href =
    val trimmed: String = raw.trim
    val absolute: Boolean = trimmed.startsWith("/")
    val parts: Seq[String] = trimmed.split("/").toSeq.map(_.trim).filterNot(_.isEmpty)
    if parts.isEmpty then new Href(absolute, Seq.empty, "", None)
    else
      val (name: String, extension: Option[String]) = Files.nameAndExtension(parts.last)
      new Href(absolute, parts.init :+ name, name, extension)
