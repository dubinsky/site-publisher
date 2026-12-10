package org.podval.tools.publish.site

/** Token from `_site_config.yml` `google-analytics`. Stored as trimmed. */
final case class GoogleAnalyticsId private (written: String) derives CanEqual:
  override def toString: String = written

object GoogleAnalyticsId:
  /** `G-` plus exactly 10 characters from `[A-Z0-9]`. Case-sensitive. No other prefix. */
  private def accept(token: String): Boolean =
    val suffix: String = token.drop(2)
    token.startsWith("G-") &&
      suffix.length == 10 &&
      suffix.forall(ch => (ch >= '0' && ch <= '9') || (ch >= 'A' && ch <= 'Z'))

  private[site] def parse(raw: String): Either[String, GoogleAnalyticsId] =
    val trimmed: String = raw.trim
    if trimmed.isEmpty then Left("google-analytics is blank")
    else if !accept(trimmed) then Left("google-analytics is not a measurement id")
    else Right(GoogleAnalyticsId(trimmed))
