package org.podval.tools.publish.util

import zio.blocks.schema.json.{Json, JsonType}
import java.io.File

object ObsidianConfig:
  def dailyNotesFolder(directory: File): Either[String, Option[Seq[String]]] =
    val file: File = File(File(directory, ".obsidian"), "daily-notes.json")
    if !file.exists then Right(None)
    else Json.parse(Files.read(file)) match
      case Left(error) => Left(s"$file: ${error.getMessage}")
      case Right(json) => json.get("folder").one match
        case Right(value) => value.unwrap(JsonType.String) match
          case Some(raw) => parseFolder(raw).map(Some(_))
          case None => Left(s"daily-notes.json folder is not a string: $file")
        case Left(_) => Left(s"daily-notes.json folder is not a string: $file")

  def parseFolder(raw: String): Either[String, Seq[String]] =
    val trimmed: String = raw.trim
    if trimmed.isEmpty then Left("folder is blank")
    else
      // -1 keeps a trailing empty segment from a trailing slash.
      val segments: Seq[String] = trimmed.split("/", -1).toSeq
      val relative: Boolean =
        !trimmed.contains('\\') &&
          !segments.exists: segment =>
            segment.isEmpty ||
              segment == "." ||
              segment == ".." ||
              Strings.isDriveLetterSegment(segment)
      if relative then Right(segments)
      else Left(s"daily-notes.json folder is not a relative path: $trimmed")

  def packageVersion(cls: Class[?]): String =
    Option(cls.getPackage.getImplementationVersion).map(_.trim).filter(_.nonEmpty).getOrElse("unknown")

  def requireDailyNotes(directory: File, version: String): Option[Seq[String]] =
    dailyNotesFolder(directory) match
      case Left(message) =>
        throw IllegalArgumentException(
          s"Malformed daily notes (org.podval.tools.publisher $version): $message"
        )
      case Right(segments) => segments
