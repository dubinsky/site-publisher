package org.podval.tools.publish.markup

import org.podval.metadata.Language
import zio.blocks.schema.yaml.{Yaml, YamlCodec}

enum LanguageCode derives CanEqual:
  case Known(language: Language, token: String)
  case Raw(token: String)

  /** Catalog code. HTML `lang`, locale, og:locale, disagreement, hreflang. */
  def code: String = this match
    case Known(language, _) => language.name
    case Raw(token) => token

  /** What the author wrote. `direction` and `scriptFamily` only. */
  def authored: String = this match
    case Known(_, token) => token
    case Raw(token) => token

object LanguageCode:
  /** Blank is absent. Does not default to English and does not lowercase. */
  def parse(raw: Option[String]): Option[LanguageCode] =
    raw.map(_.trim).filter(_.nonEmpty).map(parseToken)

  def codec: YamlCodec[LanguageCode] = new YamlCodec[LanguageCode]:
    def encodeValue(code: LanguageCode): Yaml = Yaml.Scalar(code.authored)

    def decodeValue(yaml: Yaml): LanguageCode = yaml match
      case Yaml.Scalar(value, _) => parse(Some(value)) match
        case Some(code) => code
        case None => error("blank language")
      case _ => error("Expected scalar value")

  /** No separate author string. Filename suffix and language directory are this.
    * The token is `language.name` (`ru`), which is what `forDefaultName` matched.
    */
  def catalog(language: Language): LanguageCode =
    Known(language, language.name)

  def parseToken(token: String): LanguageCode =
    val primary: String = token.takeWhile(c => c != '-' && c != '_')
    Language.forName(token).orElse(Language.forName(primary)) match
      case Some(language) => Known(language, token)
      case None => Raw(token)

  private val rtlPrimary: Set[String] = Set("ar", "ota", "fa", "he", "yi")

  /** `base.css` `[lang]` direction. Not the catalog parse.
    * Primary stops at `-` only, then is lowercased. `_` is not a separator.
    * Latin exceptions are case-sensitive and win.
    */
  def direction(code: String): String =
    if code.contains("ar-Latn-") || code.contains("ota-Latn-") then "ltr"
    else
      val primary: String = hyphenPrimary(code)
      if rtlPrimary.contains(primary) || code.contains("-Arab-AR") then "rtl"
      else "ltr"

  /** `PageHeader.hasDocumentScript`. Not the direction rule: `ar-Latn-…` is still the Arabic blocks. */
  def scriptFamily(code: String): Character.UnicodeBlock => Boolean =
    val primary: String = hyphenPrimary(code)
    if primary == "he" || primary == "yi" then block => block.eq(Character.UnicodeBlock.HEBREW)
    else if rtlPrimary.contains(primary) || code.contains("-Arab-AR") then arabicBlock
    else _ => true

  private def hyphenPrimary(code: String): String =
    code.takeWhile(_ != '-').toLowerCase

  private def arabicBlock(block: Character.UnicodeBlock): Boolean =
    block.eq(Character.UnicodeBlock.ARABIC) ||
      block.eq(Character.UnicodeBlock.ARABIC_SUPPLEMENT) ||
      block.eq(Character.UnicodeBlock.ARABIC_EXTENDED_A) ||
      block.eq(Character.UnicodeBlock.ARABIC_PRESENTATION_FORMS_A) ||
      block.eq(Character.UnicodeBlock.ARABIC_PRESENTATION_FORMS_B)
