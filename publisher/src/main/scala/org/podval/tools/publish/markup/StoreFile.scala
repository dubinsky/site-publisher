package org.podval.tools.publish.markup

final case class StoreFile private (name: String) derives CanEqual

object StoreFile:
  def parse(name: String): Either[String, StoreFile] =
    if safeSegment(name) then Right(StoreFile(name)) else Left(name)

  // `.` and `..` must not reach `normalize` from a store file name or a selector.
  private[publish] def safeSegment(segment: String): Boolean =
    segment.nonEmpty && !segment.contains('/') && segment != "." && segment != ".."
