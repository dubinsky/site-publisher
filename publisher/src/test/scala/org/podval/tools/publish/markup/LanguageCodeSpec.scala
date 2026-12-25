package org.podval.tools.publish.markup

import org.podval.metadata.Language
import org.scalatest.funsuite.AnyFunSuite

final class LanguageCodeSpec extends AnyFunSuite:
  test("ar, ota, and fa are rtl") {
    assert(direction("ar") == "rtl")
    assert(direction("ota") == "rtl")
    assert(direction("fa") == "rtl")
  }

  test("the issue RTL languages follow their default script") {
    assert(direction("arc") == "rtl")
    assert(direction("ur") == "rtl")
    assert(direction("ps") == "rtl")
    assert(direction("sd") == "rtl")
    assert(direction("ug") == "rtl")
    assert(direction("dv") == "rtl")
    assert(direction("syr") == "rtl")
    assert(direction("jrb") == "rtl")
    assert(direction("ARC") == "rtl")
    assert(direction("ur_PK") == "rtl")
  }

  test("a script subtag overrides the language default, including he-Latn") {
    assert(direction("ar-Latn") == "ltr")
    assert(direction("ota-Latn") == "ltr")
    assert(direction("ar-Latn-EG") == "ltr")
    assert(direction("ota-Latn-EG") == "ltr")
    assert(direction("AR-latn") == "ltr")
    assert(direction("ar_Latn") == "ltr")
    assert(direction("he-Latn") == "ltr")
    assert(direction("he-Latn-IL") == "ltr")
    assert(direction("arc-Latn") == "ltr")
    assert(direction("en-Arab") == "rtl")
    assert(direction("az-Arab") == "rtl")
    assert(direction("sr-Latn") == "ltr")
  }

  test("extension and private-use subtags are not scripts") {
    assert(direction("he-u-nu-latn") == "rtl")
    assert(direction("he-IL-u-nu-latn") == "rtl")
    assert(direction("ar-EG-u-nu-latn") == "rtl")
    assert(direction("he-x-test") == "rtl")
    assert(direction("he-Latn-u-ca-hebr") == "ltr")
    assert(direction("en-u-nu-arab") == "ltr")
  }

  test("ar-Latn-EG, ota-Latn-EG, and fa match Arabic and not Hebrew") {
    assert(script("ar-Latn-EG")(Character.UnicodeBlock.ARABIC))
    assert(!script("ar-Latn-EG")(Character.UnicodeBlock.HEBREW))
    assert(script("ota-Latn-EG")(Character.UnicodeBlock.ARABIC))
    assert(!script("ota-Latn-EG")(Character.UnicodeBlock.HEBREW))
    assert(script("fa")(Character.UnicodeBlock.ARABIC))
    assert(!script("fa")(Character.UnicodeBlock.HEBREW))
  }

  test("underscore is a direction separator and HE lowercases into the set") {
    assert(direction("he_IL") == "rtl")
    assert(direction("HE") == "rtl")
    assert(direction("he-IL") == "rtl")
  }

  test("Arab and AR subtags are rtl and an Arabic block") {
    val code: String = "xx-Arab-AR"
    assert(direction(code) == "rtl")
    assert(direction("xx-arab-ar") == "rtl")
    assert(script(code)(Character.UnicodeBlock.ARABIC))
    assert(!script(code)(Character.UnicodeBlock.HEBREW))
  }

  test("he and yi match Hebrew and not Arabic") {
    assert(script("he")(Character.UnicodeBlock.HEBREW))
    assert(!script("he")(Character.UnicodeBlock.ARABIC))
    assert(script("he_IL")(Character.UnicodeBlock.HEBREW))
    assert(!script("he_IL")(Character.UnicodeBlock.ARABIC))
    assert(script("yi")(Character.UnicodeBlock.HEBREW))
    assert(!script("yi")(Character.UnicodeBlock.ARABIC))
    assert(script("he-Latn")(Character.UnicodeBlock.HEBREW))
    assert(!script("he-Latn")(Character.UnicodeBlock.ARABIC))
    assert(script("arc")(Character.UnicodeBlock.HEBREW))
    assert(!script("arc")(Character.UnicodeBlock.ARABIC))
  }

  test("Arabic-script languages match Arabic, Syriac matches Syriac, and Dhivehi matches Thaana") {
    assert(script("ur")(Character.UnicodeBlock.ARABIC))
    assert(!script("ur")(Character.UnicodeBlock.HEBREW))
    assert(script("jrb")(Character.UnicodeBlock.HEBREW))
    assert(!script("jrb")(Character.UnicodeBlock.ARABIC))
    assert(script("syr")(Character.UnicodeBlock.SYRIAC))
    assert(!script("syr")(Character.UnicodeBlock.ARABIC))
    assert(script("dv")(Character.UnicodeBlock.THAANA))
    assert(!script("dv")(Character.UnicodeBlock.ARABIC))
    assert(script("en-Arab")(Character.UnicodeBlock.ARABIC))
  }

  test("parseToken keeps the authored token and direction reads it") {
    val heIl: LanguageCode = LanguageCode.parseToken("he_IL")
    assert(heIl == LanguageCode.Known(Language.Hebrew, "he_IL"))
    assert(heIl.code == "he")
    assert(heIl.direction == "rtl")
    assert(heIl.direction == LanguageCode.parseToken(heIl.code).direction)

    val hebrew: LanguageCode = LanguageCode.parseToken("Hebrew")
    assert(hebrew == LanguageCode.Known(Language.Hebrew, "Hebrew"))
    assert(hebrew.code == "he")
    assert(hebrew.direction == "ltr")

    val arLatn: LanguageCode = LanguageCode.parseToken("ar-Latn-EG")
    assert(arLatn == LanguageCode.Raw("ar-Latn-EG"))
    assert(arLatn.direction == "ltr")

    val he: LanguageCode = LanguageCode.parseToken("he")
    assert(he == LanguageCode.Known(Language.Hebrew, "he"))
    assert(he.code == "he")
    assert(he.direction == "rtl")
  }

  private def direction(token: String): String = LanguageCode.parseToken(token).direction

  private def script(token: String): Character.UnicodeBlock => Boolean =
    LanguageCode.parseToken(token).scriptFamily
