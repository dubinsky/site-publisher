package org.podval.tools.publish.site

final case class StoreFile private (name: String) derives CanEqual

object StoreFile:
  def parse(name: String): Either[String, StoreFile] =
    if Path.safeSegment(name) then Right(StoreFile(name)) else Left(name)
