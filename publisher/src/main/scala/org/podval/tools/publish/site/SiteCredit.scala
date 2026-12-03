package org.podval.tools.publish.site

/** Surrounding space removed. Blank text is absent. `Config` still holds the YAML text. */
final case class SiteCredit(
  title: Option[String],
  attributionName: Option[String],
  attributionUrl: Option[String],
  licenseName: Option[String],
  licenseLink: Option[String]
) derives CanEqual

object SiteCredit:
  def from(config: Config): SiteCredit =
    SiteCredit(
      title = trimmed(config.title),
      attributionName = config.attribution.flatMap(attribution => trimmed(attribution.name)),
      attributionUrl = config.attribution.flatMap(_.url).flatMap(trimmed),
      licenseName = config.license.flatMap(license => trimmed(license.name)),
      licenseLink = config.license.flatMap(_.link).flatMap(trimmed)
    )

  private def trimmed(raw: String): Option[String] =
    Option(raw).map(_.trim).filter(_.nonEmpty)
