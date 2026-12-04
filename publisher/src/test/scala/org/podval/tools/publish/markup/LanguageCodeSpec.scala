package org.podval.tools.publish.markup

import org.scalatest.funsuite.AnyFunSuite

final class LanguageCodeSpec extends AnyFunSuite:
  test("ar, ota, and fa are rtl") {
    assert(LanguageCode.direction("ar") == "rtl")
    assert(LanguageCode.direction("ota") == "rtl")
    assert(LanguageCode.direction("fa") == "rtl")
  }

  test("ar-Latn-EG and ota-Latn-EG are ltr") {
    assert(LanguageCode.direction("ar-Latn-EG") == "ltr")
    assert(LanguageCode.direction("ota-Latn-EG") == "ltr")
  }

  test("ar-Latn-EG, ota-Latn-EG, and fa match Arabic and not Hebrew") {
    assert(LanguageCode.scriptFamily("ar-Latn-EG")(Character.UnicodeBlock.ARABIC))
    assert(!LanguageCode.scriptFamily("ar-Latn-EG")(Character.UnicodeBlock.HEBREW))
    assert(LanguageCode.scriptFamily("ota-Latn-EG")(Character.UnicodeBlock.ARABIC))
    assert(!LanguageCode.scriptFamily("ota-Latn-EG")(Character.UnicodeBlock.HEBREW))
    assert(LanguageCode.scriptFamily("fa")(Character.UnicodeBlock.ARABIC))
    assert(!LanguageCode.scriptFamily("fa")(Character.UnicodeBlock.HEBREW))
  }

  test("underscore is not a direction separator and HE lowercases into the set") {
    assert(LanguageCode.direction("he_IL") == "ltr")
    assert(LanguageCode.direction("HE") == "rtl")
  }

  test("a code containing -Arab-AR is rtl and an Arabic block") {
    val code: String = "xx-Arab-AR"
    assert(LanguageCode.direction(code) == "rtl")
    assert(LanguageCode.scriptFamily(code)(Character.UnicodeBlock.ARABIC))
    assert(!LanguageCode.scriptFamily(code)(Character.UnicodeBlock.HEBREW))
  }

  test("he and yi match Hebrew and not Arabic") {
    assert(LanguageCode.scriptFamily("he")(Character.UnicodeBlock.HEBREW))
    assert(!LanguageCode.scriptFamily("he")(Character.UnicodeBlock.ARABIC))
    assert(LanguageCode.scriptFamily("yi")(Character.UnicodeBlock.HEBREW))
    assert(!LanguageCode.scriptFamily("yi")(Character.UnicodeBlock.ARABIC))
  }
