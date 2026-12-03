package org.podval.tools.publish.util

import org.scalatest.funsuite.AnyFunSuite

final class FolioFontSpec extends AnyFunSuite:
  test("woff2 listed before truetype selects the truetype url") {
    val css: String =
      """@font-face {
        |  font-family: 'Noto Serif';
        |  src: url(https://fonts.gstatic.com/s/notoserif/v1/NotoSerif.woff2) format('woff2'),
        |       url(https://fonts.gstatic.com/s/notoserif/v1/NotoSerif.ttf) format('truetype');
        |}
        |""".stripMargin
    assert(FolioFont.fontUrl(css).contains("https://fonts.gstatic.com/s/notoserif/v1/NotoSerif.ttf"))
  }
