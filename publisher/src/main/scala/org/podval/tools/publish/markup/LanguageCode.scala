package org.podval.tools.publish.markup

import org.podval.metadata.Language
import zio.blocks.schema.yaml.{Yaml, YamlCodec}
import java.util.Locale

enum LanguageCode derives CanEqual:
  case Known(language: Language, token: String)
  case Raw(token: String)

  /** Catalog code. HTML `lang`, locale, og:locale, disagreement, hreflang. */
  def code: String = this match
    case Known(language, _) => language.name
    case Raw(token) => token

  /** What the author wrote. `direction` and `scriptFamily` read this, never `code`. */
  def authored: String = this match
    case Known(_, token) => token
    case Raw(token) => token

  /** HTML `dir` of `authored`. CSS reads `[dir]`; it does not re-derive direction from `[lang]`. */
  def direction: String = LanguageCode.directionOf(authored)

  /** `DocumentHeaderTable.hasDocumentScript`. Not the direction rule: `ar-Latn` is still the Arabic blocks. */
  def scriptFamily: Character.UnicodeBlock => Boolean = LanguageCode.scriptFamilyOf(authored)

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

  /** Primary stops at `-` or `_`, then is lowercased. Latin `Latn` wins as a whole subtag. */
  private def directionOf(token: String): String =
    if latinScript(token) then "ltr"
    else
      val primary: String = primarySubtag(token)
      if rtlPrimary.contains(primary) || arabAr(token) then "rtl"
      else "ltr"

  private def scriptFamilyOf(token: String): Character.UnicodeBlock => Boolean =
    val primary: String = primarySubtag(token)
    if primary == "he" || primary == "yi" then block => block.eq(Character.UnicodeBlock.HEBREW)
    else if rtlPrimary.contains(primary) || arabAr(token) then arabicBlock
    else _ => true

  private def primarySubtag(code: String): String =
    code.takeWhile(c => c != '-' && c != '_').toLowerCase(Locale.ROOT)

  private def subtags(code: String): Seq[String] =
    code.split("[-_]", -1).toSeq.filter(_.nonEmpty).map(_.toLowerCase(Locale.ROOT))

  private def hasSubtag(code: String, name: String): Boolean =
    subtags(code).contains(name)

  private def latinScript(token: String): Boolean =
    val primary: String = primarySubtag(token)
    (primary == "ar" || primary == "ota") && hasSubtag(token, "latn")

  private def arabAr(token: String): Boolean =
    hasSubtag(token, "arab") && hasSubtag(token, "ar")

  private def arabicBlock(block: Character.UnicodeBlock): Boolean =
    block.eq(Character.UnicodeBlock.ARABIC) ||
      block.eq(Character.UnicodeBlock.ARABIC_SUPPLEMENT) ||
      block.eq(Character.UnicodeBlock.ARABIC_EXTENDED_A) ||
      block.eq(Character.UnicodeBlock.ARABIC_PRESENTATION_FORMS_A) ||
      block.eq(Character.UnicodeBlock.ARABIC_PRESENTATION_FORMS_B)
