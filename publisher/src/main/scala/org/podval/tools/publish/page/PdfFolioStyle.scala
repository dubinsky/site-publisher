package org.podval.tools.publish.page

import com.microsoft.playwright.Page as PlaywrightPage
import org.podval.tools.publish.util.{AwtUtil, Files}
import scala.jdk.CollectionConverters.MapHasAsScala
import scala.util.control.NonFatal
import java.awt.Color

/** Computed `.folio` used by PdfPageNumbers (`font-family` stack, size, weight,
  * italic, color). Defaults to body type in print.css; override `.folio` in CSS.
  * Outer-edge position is not taken from CSS. */
final class PdfFolioStyle(
  val fontFamily: String,
  val fontSizePt: Float,
  val fontWeight: Int,
  val italic: Boolean,
  val color: Color
)

object PdfFolioStyle:
  lazy val js: String = Files.readResource("/org/podval/tools/publish/util/pdfFolioStyle.js")

  val fallback: PdfFolioStyle = PdfFolioStyle(
    fontFamily = "Times",
    fontSizePt = 10f,
    fontWeight = 400,
    italic = false,
    color = Color(0x33, 0x33, 0x33)
  )

  // `.folio` uses `--small-font-size`, 14 CSS px at the default 16px root.
  private val defaultFontSizePx: Double = 14.0
  private val defaultFontWeight: Double = 400.0

  def forPage(page: PlaywrightPage): PdfFolioStyle =
    try
      val raw = page.evaluate(s"(() => { ${PdfFolioStyle.js}; return pdfFolioStyle(); })()")
        .asInstanceOf[java.util.Map[String, Matchable]]
        .asScala
        .toMap
      fromProbe(raw)
    catch
      case NonFatal(_) => fallback

  private[page] def fromProbe(raw: Map[String, Matchable]): PdfFolioStyle =
    if raw.isEmpty then fallback
    else
      def str(key: String): String = raw.get(key).map(String.valueOf).getOrElse("")

      def num(key: String, default: Double): Double = raw.get(key) match
        case Some(n: java.lang.Number) =>
          val value: Double = n.doubleValue
          if value.isNaN then default else value
        case Some(s: String) =>
          try
            val value: Double = s.toDouble
            if value.isNaN then default else value
          catch case _: NumberFormatException => default
        case _ => default

      def bool(key: String): Boolean = raw.get(key) match
        case Some(b: java.lang.Boolean) => b.booleanValue
        case Some(s: String) => s.toBoolean
        case _ => false

      try
        PdfFolioStyle(
          fontFamily = str("fontFamily"),
          fontSizePt = (num("fontSizePx", defaultFontSizePx) * PdfPageSize.pointsPerInch / PdfPageSize.cssPxPerIn).toFloat,
          fontWeight = num("fontWeight", defaultFontWeight).toInt,
          italic = bool("italic"),
          color = AwtUtil.parseColor(str("color"))
        )
      catch
        case NonFatal(_) => fallback
