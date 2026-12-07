package org.podval.tools.publish.markup

import zio.blocks.schema.Schema

final case class StoreFile private (name: String) derives CanEqual

object StoreFile:
  def parse(name: String): Either[String, StoreFile] =
    if safeSegment(name) then Right(StoreFile(name)) else Left(name)

  // `.` and `..` must not reach `normalize` from a store file name or a selector.
  private[publish] def safeSegment(segment: String): Boolean =
    segment.nonEmpty && !segment.contains('/') && segment != "." && segment != ".."

  // Forced by XmlCodecRecord.fieldInfo even though Axis.selector is transient.
  // Decode of a bad token must not reach this transform. Do not drop @Modifier.transient.
  given schema: Schema[StoreFile] = Schema[String].transform(
    to = raw => parse(raw).fold(
      rejected => throw IllegalArgumentException(s"StoreFile is transient: $rejected"),
      identity
    ),
    from = _.name
  )
