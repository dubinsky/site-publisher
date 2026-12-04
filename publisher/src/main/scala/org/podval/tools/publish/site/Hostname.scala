package org.podval.tools.publish.site

import java.net.{URI, URISyntaxException}

/** Hostname as written in `_site_config.yml`. Not a URL. Not lowercased. */
final case class Hostname private (written: String) derives CanEqual:
  override def toString: String = written

object Hostname:
  private[site] def parse(field: String, raw: String): Either[String, Hostname] =
    error(field, raw) match
      case Some(message) => Left(message)
      case None => Right(Hostname(raw))

  private def error(field: String, raw: String): Option[String] =
    if raw.trim.isEmpty then Some(s"$field is blank")
    else if raw != raw.trim then Some(s"$field has surrounding space")
    else
      val parsed: Option[URI] =
        try Some(URI("https://" + raw))
        catch case _: URISyntaxException => None
      val host: String = parsed.flatMap(uri => Option(uri.getHost)).getOrElse("")
      val nothingElse: Boolean = parsed.exists: uri =>
        uri.getRawUserInfo == null &&
          uri.getPort == -1 &&
          (uri.getRawPath == null || uri.getRawPath.isEmpty) &&
          uri.getRawQuery == null &&
          uri.getRawFragment == null
      val ok: Boolean =
        nothingElse && host.equalsIgnoreCase(raw) && raw.contains('.')
      if ok then None else Some(s"$field is not a hostname")
