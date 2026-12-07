package org.podval.tools.publish.site

final case class PageRef private (written: String) derives CanEqual:
  override def toString: String = written

object PageRef:
  private[site] def parse(field: String, raw: String): Either[String, PageRef] =
    val trimmed: String = raw.trim
    if trimmed.isEmpty then Left(s"$field is blank")
    else Right(PageRef(trimmed))
