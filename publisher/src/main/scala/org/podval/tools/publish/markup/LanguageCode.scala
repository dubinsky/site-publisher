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

  /** HTML `dir` of `authored`: script subtag, else the language default script. CSS reads `[dir]`; it does not re-derive direction from `[lang]`. */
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

  /** Default scripts for the languages this publisher treats as RTL when no script subtag is present. */
  private val defaultScript: Map[String, String] = Map(
    "ar" -> "arab",
    "ota" -> "arab",
    "fa" -> "arab",
    "ur" -> "arab",
    "ps" -> "arab",
    "sd" -> "arab",
    "ug" -> "arab",
    "jrb" -> "hebr",
    "he" -> "hebr",
    "yi" -> "hebr",
    "arc" -> "hebr",
    "syr" -> "syrc",
    "dv" -> "thaa"
  )

  private val rtlScripts: Set[String] = Set("arab", "hebr", "syrc", "thaa")

  /** Script subtag wins. Otherwise the language default script. Unknown stays LTR. */
  private def directionOf(token: String): String =
    if rtlScripts.contains(directionScript(token)) then "rtl" else "ltr"

  private def scriptFamilyOf(token: String): Character.UnicodeBlock => Boolean =
    familyScript(token) match
      case "hebr" => block => block.eq(Character.UnicodeBlock.HEBREW)
      case "arab" => arabicBlock
      case "syrc" => block => block.eq(Character.UnicodeBlock.SYRIAC)
      case "thaa" => block => block.eq(Character.UnicodeBlock.THAANA)
      case _ => _ => true

  /** Explicit script, including `Latn`. Empty when the tag has no script subtag.
    * Extension and private-use subtags (after a singleton such as `u` or `x`) are not scripts. */
  private def scriptSubtag(token: String): Option[String] =
    subtags(token).drop(1).takeWhile(_.length != 1)
      .find(subtag => subtag.length == 4 && subtag.forall(_.isLetter))

  private def directionScript(token: String): String =
    scriptSubtag(token).orElse(defaultScript.get(primarySubtag(token))).getOrElse("")

  /** A Latin or other LTR script does not change the document-script family. */
  private def familyScript(token: String): String =
    scriptSubtag(token).filter(rtlScripts.contains)
      .orElse(defaultScript.get(primarySubtag(token)))
      .getOrElse("")

  private def primarySubtag(code: String): String =
    code.takeWhile(c => c != '-' && c != '_').toLowerCase(Locale.ROOT)

  private def subtags(code: String): Seq[String] =
    code.split("[-_]", -1).toSeq.filter(_.nonEmpty).map(_.toLowerCase(Locale.ROOT))

  private def arabicBlock(block: Character.UnicodeBlock): Boolean =
    block.eq(Character.UnicodeBlock.ARABIC) ||
      block.eq(Character.UnicodeBlock.ARABIC_SUPPLEMENT) ||
      block.eq(Character.UnicodeBlock.ARABIC_EXTENDED_A) ||
      block.eq(Character.UnicodeBlock.ARABIC_PRESENTATION_FORMS_A) ||
      block.eq(Character.UnicodeBlock.ARABIC_PRESENTATION_FORMS_B)
