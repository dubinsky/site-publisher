package org.podval.tools.publish.site

import org.podval.metadata.Language
import org.podval.tools.publish.markup.LanguageCode
import java.util.Locale

final case class SiteLanguage(code: Option[LanguageCode]) derives CanEqual:
  /** Catalog language for interface strings. A raw token, including `ar`, stays English. */
  def interface: Language =
    code.collect { case LanguageCode.Known(language, _) => language }.getOrElse(Language.English)

  /** HTML `lang`. Missing or blank config is `en`. A raw token is not rewritten. */
  def htmlToken: String = code.map(_.code).getOrElse("en")

  /** `base.css` direction of the authored token. Not `htmlToken`, and not `interface`. */
  def direction: String =
    code.fold(LanguageCode.catalog(Language.English).direction)(_.direction)

  /** Entity-list collator. Missing or blank stays `Locale.ROOT`, not English.
    * A raw token uses that token. A known code uses `language.name`. */
  def locale: Locale =
    code.fold(Locale.ROOT)(parsed => Locale.forLanguageTag(parsed.code.replace('_', '-')))

object SiteLanguage:
  def fromConfig(lang: Option[LanguageCode]): SiteLanguage =
    SiteLanguage(lang)
