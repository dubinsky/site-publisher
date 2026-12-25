package org.podval.tools.publish.site

/** Credit lines from decoded config. Names are already trimmed. */
final case class SiteCredit(
  title: Option[String],
  attributionName: Option[String],
  attributionDomain: Option[Hostname],
  licenseName: Option[String],
  licenseLink: Option[HttpUrl]
) derives CanEqual

object SiteCredit:
  def from(config: Config): SiteCredit =
    SiteCredit(
      title = Option(config.title).filter(_.nonEmpty),
      attributionName = config.attribution.map(_.name),
      attributionDomain = config.attribution.flatMap(_.domain),
      licenseName = config.license.map(_.name),
      licenseLink = config.license.flatMap(_.link)
    )
