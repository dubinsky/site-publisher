package org.podval.tools.publish.markup

import org.podval.metadata.Language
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

  test("parseToken keeps the authored token and direction reads it") {
    val heIl: LanguageCode = LanguageCode.parseToken("he_IL")
    assert(heIl == LanguageCode.Known(Language.Hebrew, "he_IL"))
    assert(heIl.code == "he")
    assert(LanguageCode.direction(heIl.authored) == "ltr")

    val hebrew: LanguageCode = LanguageCode.parseToken("Hebrew")
    assert(hebrew == LanguageCode.Known(Language.Hebrew, "Hebrew"))
    assert(hebrew.code == "he")
    assert(LanguageCode.direction(hebrew.authored) == "ltr")

    val arLatn: LanguageCode = LanguageCode.parseToken("ar-Latn-EG")
    assert(arLatn == LanguageCode.Raw("ar-Latn-EG"))
    assert(LanguageCode.direction(arLatn.authored) == "ltr")

    val he: LanguageCode = LanguageCode.parseToken("he")
    assert(he == LanguageCode.Known(Language.Hebrew, "he"))
    assert(he.code == "he")
    assert(LanguageCode.direction(he.authored) == "rtl")
  }
