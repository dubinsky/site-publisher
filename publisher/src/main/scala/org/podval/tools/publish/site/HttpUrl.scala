package org.podval.tools.publish.site

import java.net.{URI, URISyntaxException}

final case class HttpUrl private (written: String) derives CanEqual:
  override def toString: String = written

object HttpUrl:
  /** `raw` may have surrounding space. Empty after trim is `$field is blank`.
    * The stored string is the trimmed authored text, not `URI.toString`. */
  private[site] def parse(field: String, raw: String): Either[String, HttpUrl] =
    val trimmed: String = raw.trim
    if trimmed.isEmpty then Left(s"$field is blank")
    else
      val parsed: Option[URI] =
        try Some(URI(trimmed))
        catch case _: URISyntaxException => None
      val schemeOk: Boolean =
        parsed.flatMap(uri => Option(uri.getScheme)).exists(scheme =>
          scheme.equalsIgnoreCase("http") || scheme.equalsIgnoreCase("https")
        )
      val hostOk: Boolean = parsed.flatMap(uri => Option(uri.getHost)).exists(_.nonEmpty)
      val noUser: Boolean = parsed.exists(_.getRawUserInfo == null)
      if schemeOk && hostOk && noUser then Right(HttpUrl(trimmed))
      else Left(s"$field is not an absolute http(s) URL: $trimmed")
