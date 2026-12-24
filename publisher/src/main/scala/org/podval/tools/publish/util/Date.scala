package org.podval.tools.publish.util

import zio.blocks.schema.yaml.{Yaml, YamlCodec}
import java.time.{LocalDate, LocalDateTime, OffsetDateTime, ZoneId}
import java.time.format.{DateTimeFormatter, DateTimeParseException}
import java.util.Locale

sealed trait Date:
  def localDate: LocalDate
  def toString: String
  def toShortString(locale: Locale): String = localDate.format(Date.shortFormat(locale))

object Date:
  given Ordering[Date] = Ordering.by(_.localDate)

  private def shortFormat(locale: Locale): DateTimeFormatter =
    DateTimeFormatter.ofPattern("LLL d, yyyy", locale)

  final case class Local(value: LocalDate) extends Date derives CanEqual:
    override def localDate: LocalDate = value
    override def toString: String = value.toString

  final case class LocalTime(value: LocalDateTime) extends Date derives CanEqual:
    override def localDate: LocalDate = value.toLocalDate
    override def toString: String = value.toString

  final case class OffsetTime(value: OffsetDateTime) extends Date derives CanEqual:
    override def localDate: LocalDate = value.toLocalDate
    override def toString: String = value.toString

  /** RFC 3339 instant in `zone`. An `OffsetTime` keeps the offset it was written with. */
  def toOffsetDateTime(date: Date, zone: ZoneId): OffsetDateTime = date match
    case offset: OffsetTime => offset.value
    case localTime: LocalTime => localTime.value.atZone(zone).toOffsetDateTime
    case local: Local =>
      local.value.atTime(java.time.LocalTime.MIDNIGHT).atZone(zone).toOffsetDateTime

  def parse(raw: String): Either[String, Date] =
    val value: String = raw.trim
    try Right(Local(LocalDate.parse(value))) // 2026-03-29
    catch case _: DateTimeParseException =>
      try Right(LocalTime(LocalDateTime.parse(value))) // 2010-01-28T14:24:00
      catch case _: DateTimeParseException =>
        try Right(OffsetTime(OffsetDateTime.parse(value))) //2010-01-28T14:24:00.004-05:00
        catch case e: DateTimeParseException => Left(s"Not a date: $value ${e.getMessage}")

  def codec: YamlCodec[Date] = new YamlCodec[Date]:
    def encodeValue(date: Date): Yaml = Yaml.Scalar(date.toString)

    def decodeValue(yaml: Yaml): Date = yaml match
      case Yaml.Scalar(value, _) => Date.parse(value) match
        case Right(date) => date
        case Left(message) => error(message)
      case _ => error("Expected scalar value")
