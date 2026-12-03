package org.podval.tools.publish.site

import org.podval.metadata.Language
import org.podval.tools.publish.markup.LanguageCode

final case class SiteLanguage(
  interface: Language,
  htmlToken: String,
  direction: String
) derives CanEqual

object SiteLanguage:
  def fromConfig(lang: Option[String]): SiteLanguage =
    val parsed: Option[LanguageCode] = LanguageCode.parse(lang)
    val interface: Language = parsed.collect { case LanguageCode.Known(language) => language }
      .getOrElse(Language.English)
    val htmlToken: String = parsed.map(_.code).getOrElse("en")
    SiteLanguage(interface, htmlToken, LanguageCode.direction(htmlToken))
