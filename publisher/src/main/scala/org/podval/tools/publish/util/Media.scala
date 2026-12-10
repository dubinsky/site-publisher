package org.podval.tools.publish.util

object Media:
  private val imageMediaTypes: Map[String, String] = Map(
    "jpg" -> "image/jpeg",
    "jpeg" -> "image/jpeg",
    "png" -> "image/png",
    "gif" -> "image/gif",
    "webp" -> "image/webp",
    "svg" -> "image/svg+xml",
    "ico" -> "image/x-icon"
  )

  def imageMediaType(extension: String): Option[String] =
    imageMediaTypes.get(extension.toLowerCase)

  def isImage(extension: String): Boolean =
    imageMediaType(extension).isDefined

  private val audioExtensions: Set[String] = Set("ogg", "mp3", "wav", "m4a")
  def isAudio(extension: String): Boolean = audioExtensions.contains(extension.toLowerCase)

  private val videoExtensions: Set[String] = Set("mp4", "webm", "ogv", "m4v")
  def isVideo(extension: String): Boolean = videoExtensions.contains(extension.toLowerCase)

  def isAsset(extension: String): Boolean =
    val lower: String = extension.toLowerCase
    isImage(lower) || isAudio(lower) || isVideo(lower) || lower == "pdf"

  def icon(extension: Option[String]): Option[Icon] = extension.map(_.toLowerCase).flatMap(icons.get)
  private val icons: Map[String, Icon] = Map(
    "pgp" -> Icon.key,
    "gpg" -> Icon.key,
    "pub" -> Icon.key,
    "css" -> Icon("css", Icon.Brands)
  )

