package org.podval.tools.publish.site

/** `Config` still holds the YAML text. */
final case class SiteCredit(
  title: Option[String],
  attributionName: Option[String],
  attributionDomain: Option[Hostname],
  licenseName: Option[String],
  licenseLink: Option[String]
) derives CanEqual

object SiteCredit:
  def from(config: Config): SiteCredit =
    SiteCredit(
      title = Option(config.title).filter(_.nonEmpty),
      attributionName = config.attribution.flatMap(attribution => trimmed(attribution.name)),
      attributionDomain = config.attribution.flatMap(_.domain),
      licenseName = config.license.flatMap(license => trimmed(license.name)),
      licenseLink = config.license.flatMap(_.link).flatMap(trimmed)
    )

  private def trimmed(raw: String): Option[String] =
    Option(raw).map(_.trim).filter(_.nonEmpty)
