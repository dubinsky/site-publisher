package org.podval.tools.publish.site

import org.podval.metadata.Language
import org.podval.tools.publish.markup.LanguageCode
import org.scalatest.funsuite.AnyFunSuite
import java.util.Locale

final class SiteLanguageSpec extends AnyFunSuite:
  private def site(lang: Option[String]): SiteLanguage =
    SiteLanguage(LanguageCode.parse(lang))

  test("SiteLanguage stores a LanguageCode and derives interface, html, direction, and locale") {
    def check(
      config: Option[String],
      code: Option[LanguageCode],
      interface: Language,
      htmlToken: String,
      direction: String,
      locale: Locale
    ): Unit =
      val parsed: SiteLanguage = site(config)
      assert(parsed == SiteLanguage(code))
      assert(parsed.code == code)
      assert(parsed.interface == interface)
      assert(parsed.htmlToken == htmlToken)
      assert(parsed.direction == direction)
      assert(parsed.locale.equals(locale))

    check(Some("ru"), Some(LanguageCode.Known(Language.Russian, "ru")), Language.Russian, "ru", "ltr",
      Locale.forLanguageTag("ru"))
    check(Some("en"), Some(LanguageCode.Known(Language.English, "en")), Language.English, "en", "ltr",
      Locale.forLanguageTag("en"))
    check(Some("en-US"), Some(LanguageCode.Known(Language.English, "en-US")), Language.English, "en", "ltr",
      Locale.forLanguageTag("en"))
    check(Some("ru-RU"), Some(LanguageCode.Known(Language.Russian, "ru-RU")), Language.Russian, "ru", "ltr",
      Locale.forLanguageTag("ru"))
    check(Some("Russian"), Some(LanguageCode.Known(Language.Russian, "Russian")), Language.Russian, "ru", "ltr",
      Locale.forLanguageTag("ru"))
    check(Some("русский"), Some(LanguageCode.Known(Language.Russian, "русский")), Language.Russian, "ru", "ltr",
      Locale.forLanguageTag("ru"))
    check(None, None, Language.English, "en", "ltr", Locale.ROOT)
    check(Some(""), None, Language.English, "en", "ltr", Locale.ROOT)
    check(Some("   "), None, Language.English, "en", "ltr", Locale.ROOT)
    check(Some("zz"), Some(LanguageCode.Raw("zz")), Language.English, "zz", "ltr", Locale.forLanguageTag("zz"))
    check(Some("ar"), Some(LanguageCode.Raw("ar")), Language.English, "ar", "rtl", Locale.forLanguageTag("ar"))
    check(Some("HE"), Some(LanguageCode.Raw("HE")), Language.English, "HE", "rtl", Locale.forLanguageTag("HE"))
    check(Some("he"), Some(LanguageCode.Known(Language.Hebrew, "he")), Language.Hebrew, "he", "rtl",
      Locale.forLanguageTag("he"))
    check(Some("Hebrew"), Some(LanguageCode.Known(Language.Hebrew, "Hebrew")), Language.Hebrew, "he", "ltr",
      Locale.forLanguageTag("he"))
    check(Some("he_IL"), Some(LanguageCode.Known(Language.Hebrew, "he_IL")), Language.Hebrew, "he", "rtl",
      Locale.forLanguageTag("he"))
    check(Some("yi"), Some(LanguageCode.Known(Language.Yiddish, "yi")), Language.Yiddish, "yi", "rtl",
      Locale.forLanguageTag("yi"))
    check(Some("ar-Latn-EG"), Some(LanguageCode.Raw("ar-Latn-EG")), Language.English, "ar-Latn-EG", "ltr",
      Locale.forLanguageTag("ar-Latn-EG"))
    check(Some("fa"), Some(LanguageCode.Raw("fa")), Language.English, "fa", "rtl", Locale.forLanguageTag("fa"))
    check(Some("ota"), Some(LanguageCode.Raw("ota")), Language.English, "ota", "rtl", Locale.forLanguageTag("ota"))
    check(Some("arc"), Some(LanguageCode.Raw("arc")), Language.English, "arc", "rtl", Locale.forLanguageTag("arc"))
    check(Some("he-Latn"), Some(LanguageCode.Known(Language.Hebrew, "he-Latn")), Language.Hebrew, "he", "ltr",
      Locale.forLanguageTag("he"))
    assert(site(Some("ru")).interface.toSpec == Language.Russian.toSpec)
    assert(site(Some("ar")).interface.toSpec == Language.English.toSpec)
    assert(!site(Some("en-US")).locale.equals(Locale.forLanguageTag("en-US")))
    assert(!site(Some("he_IL")).locale.equals(Locale.forLanguageTag("he-IL")))
    assert(!site(None).locale.equals(Locale.forLanguageTag("en")))
  }
