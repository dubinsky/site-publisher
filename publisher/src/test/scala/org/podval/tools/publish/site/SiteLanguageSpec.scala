package org.podval.tools.publish.site

import org.podval.metadata.Language
import org.scalatest.funsuite.AnyFunSuite

final class SiteLanguageSpec extends AnyFunSuite:
  private def site(lang: Option[String]): SiteLanguage = SiteLanguage.fromConfig(lang)

  test("fromConfig keeps Known as the interface and defaults unknown to English") {
    assert(site(Some("ru")) == SiteLanguage(Language.Russian, "ru", "ltr"))
    assert(site(Some("en")) == SiteLanguage(Language.English, "en", "ltr"))
    assert(site(Some("en-US")) == SiteLanguage(Language.English, "en", "ltr"))
    assert(site(Some("ru-RU")) == SiteLanguage(Language.Russian, "ru", "ltr"))
    assert(site(Some("Russian")) == SiteLanguage(Language.Russian, "ru", "ltr"))
    assert(site(Some("русский")) == SiteLanguage(Language.Russian, "ru", "ltr"))
    assert(site(None) == SiteLanguage(Language.English, "en", "ltr"))
    assert(site(Some("")) == SiteLanguage(Language.English, "en", "ltr"))
    assert(site(Some("zz")) == SiteLanguage(Language.English, "zz", "ltr"))
    assert(site(Some("ar")) == SiteLanguage(Language.English, "ar", "rtl"))
    assert(site(Some("HE")) == SiteLanguage(Language.English, "HE", "rtl"))
    assert(site(Some("he")) == SiteLanguage(Language.Hebrew, "he", "rtl"))
    assert(site(Some("Hebrew")) == SiteLanguage(Language.Hebrew, "he", "rtl"))
    assert(site(Some("yi")) == SiteLanguage(Language.Yiddish, "yi", "rtl"))
    assert(site(Some("ar-Latn-EG")) == SiteLanguage(Language.English, "ar-Latn-EG", "ltr"))
    assert(site(Some("fa")) == SiteLanguage(Language.English, "fa", "rtl"))
    assert(site(Some("ota")) == SiteLanguage(Language.English, "ota", "rtl"))
    assert(site(Some("ru")).interface.toSpec == Language.Russian.toSpec)
    assert(site(Some("ar")).interface.toSpec == Language.English.toSpec)
  }
