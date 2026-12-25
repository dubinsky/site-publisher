package org.podval.tools.publish.path

import org.podval.tools.publish.util.{Files, Media}
import java.util.Locale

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
      val (name: String, extension: Option[String]) = pageNameAndExtension(parts.last)
      new Href(absolute, parts.init :+ name, name, extension)

  // A wiki-link target, alias, permalink, or inbound URL names a page.
  // Split a last-dot suffix only when it is a published file type.
  // On-disk files still use `Files.nameAndExtension`.
  private[publish] def pageNameAndExtension(fullName: String): (String, Option[String]) =
    Files.nameAndExtension(fullName) match
      case split @ (_, Some(extension)) if isPublishedExtension(extension) => split
      case _ => (fullName, None)

  private[publish] def isPublishedExtension(extension: String): Boolean =
    publishedExtensions.contains(extension.toLowerCase(Locale.ROOT))

  private[publish] val publishedExtensions: Set[String] = Set(
    "html", "md", "markdown", "adoc", "asciidoc", "xml",
    "jpg", "jpeg", "png", "gif", "webp", "svg", "ico",
    "ogg", "mp3", "wav", "m4a", "mp4", "webm", "ogv", "m4v", "pdf",
    "json", "txt", "css", "js",
    "yaml", "yml",
    "pgp", "gpg", "pub"
  )
