package org.podval.tools.publish.site

import zio.blocks.schema.Schema

final case class StoreFile private (name: String) derives CanEqual

object StoreFile:
  def parse(name: String): Either[String, StoreFile] =
    if Path.safeSegment(name) then Right(StoreFile(name)) else Left(name)

  // StoreIndex derivation still needs a field schema. It must not skip parse.
  given schema: Schema[StoreFile] = Schema[String].transform(
    to = name =>
      parse(name) match
        case Right(file) => file
        case Left(rejected) => throw IllegalArgumentException(rejected)
    ,
    from = _.name
  )
