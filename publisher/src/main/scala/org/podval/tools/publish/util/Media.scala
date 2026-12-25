package org.podval.tools.publish.util

import java.util.Locale

object Media:
  private val imageMediaTypes: Map[String, String] = Map(
    "jpg" -> "image/jpeg",
    "jpeg" -> "image/jpeg",
    "png" -> "image/png",
    "gif" -> "image/gif",
    "webp" -> "image/webp",
    "avif" -> "image/avif",
    "svg" -> "image/svg+xml",
    "ico" -> "image/x-icon"
  )

  def imageMediaType(extension: String): Option[String] =
    imageMediaTypes.get(extension.toLowerCase(Locale.ROOT))

  def isImage(extension: String): Boolean =
    imageMediaType(extension).isDefined

  private val audioExtensions: Set[String] = Set("ogg", "mp3", "wav", "m4a", "flac", "opus", "aac")
  def isAudio(extension: String): Boolean = audioExtensions.contains(extension.toLowerCase(Locale.ROOT))

  private val videoExtensions: Set[String] = Set("mp4", "webm", "ogv", "m4v", "mov")
  def isVideo(extension: String): Boolean = videoExtensions.contains(extension.toLowerCase(Locale.ROOT))

  def isAsset(extension: String): Boolean =
    val lower: String = extension.toLowerCase(Locale.ROOT)
    isImage(lower) || isAudio(lower) || isVideo(lower) || lower == "pdf"

  def icon(extension: Option[String]): Option[Icon] = extension.map(_.toLowerCase(Locale.ROOT)).flatMap(icons.get)
  private val icons: Map[String, Icon] = Map(
    "pgp" -> Icon.key,
    "gpg" -> Icon.key,
    "pub" -> Icon.key,
    "css" -> Icon("css", Icon.Brands)
  )

