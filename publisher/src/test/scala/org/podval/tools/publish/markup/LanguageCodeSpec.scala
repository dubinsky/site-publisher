package org.podval.tools.publish.markup

import org.podval.metadata.Language
import org.scalatest.funsuite.AnyFunSuite

final class LanguageCodeSpec extends AnyFunSuite:
  test("ar, ota, and fa are rtl") {
    assert(direction("ar") == "rtl")
    assert(direction("ota") == "rtl")
    assert(direction("fa") == "rtl")
  }

  test("ar-Latn and ota-Latn are ltr, with or without a region") {
    assert(direction("ar-Latn") == "ltr")
    assert(direction("ota-Latn") == "ltr")
    assert(direction("ar-Latn-EG") == "ltr")
    assert(direction("ota-Latn-EG") == "ltr")
    assert(direction("AR-latn") == "ltr")
    assert(direction("ar_Latn") == "ltr")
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
