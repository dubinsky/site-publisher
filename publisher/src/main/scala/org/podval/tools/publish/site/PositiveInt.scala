package org.podval.tools.publish.site

/** Integer that is at least 1. `paginate-posts` is this value when the key is present. */
final case class PositiveInt private (value: Int) derives CanEqual

object PositiveInt:
  private[site] def parse(field: String, n: Int): Either[String, PositiveInt] =
    if n < 1 then Left(s"$field must be at least 1: $n")
    else Right(PositiveInt(n))
