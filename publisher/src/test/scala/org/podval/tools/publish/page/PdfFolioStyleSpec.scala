package org.podval.tools.publish.page

import org.scalatest.funsuite.AnyFunSuite

final class PdfFolioStyleSpec extends AnyFunSuite:
  test("missing probe values use 14px size and weight 400, not one shared 14") {
    val style: PdfFolioStyle = PdfFolioStyle.fromProbe(Map(
      "fontFamily" -> "Times",
      "color" -> "rgb(51, 51, 51)"
    ))
    assert(math.abs(style.fontSizePt - 10.5f) < 0.01f, style.fontSizePt)
    assert(style.fontWeight == 400, style.fontWeight)
  }

  test("empty probe uses the fallback style") {
    assert(PdfFolioStyle.fromProbe(Map.empty).fontWeight == PdfFolioStyle.fallback.fontWeight)
    assert(PdfFolioStyle.fromProbe(Map.empty).fontSizePt == PdfFolioStyle.fallback.fontSizePt)
  }

  test("numeric probe values are kept") {
    val style: PdfFolioStyle = PdfFolioStyle.fromProbe(Map(
      "fontFamily" -> "Helvetica",
      "fontSizePx" -> java.lang.Double.valueOf(18.0),
      "fontWeight" -> java.lang.Integer.valueOf(700),
      "italic" -> java.lang.Boolean.TRUE,
      "color" -> "rgb(17, 34, 51)"
    ))
    assert(math.abs(style.fontSizePt - 13.5f) < 0.01f, style.fontSizePt)
    assert(style.fontWeight == 700, style.fontWeight)
    assert(style.italic)
  }
