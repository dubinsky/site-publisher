package org.podval.tools.publish.markup

import org.podval.xml.{Xml, XmlParser}
import org.scalatest.funsuite.AnyFunSuite

final class PlainTextSpec extends AnyFunSuite:
  private def parse(xml: String): Xml.Element = XmlParser.parseXmlOrThrow(xml)

  test("a combining mark stays on the joined break-no word") {
    val pointed: String = "\u05E9\u05B8\u05DC\u05D5\u05B9"
    val rest: String = "\u05DD"
    val root: Xml.Element = parse(
      s"""<TEI><text><body><p>$pointed-<lb break="no"/>$rest</p></body></text></TEI>"""
    )
    val text: String = PlainText.diplomaticBody(root)
    assert(text.contains(s"$pointed-$rest $pointed$rest"), text)
  }

  test("a long run of break-no hyphens joins each word") {
    val count: Int = 3000
    val body: String = Seq.fill(count)("""wo-<lb break="no"/>rd""").mkString(" ")
    val text: String = PlainText.diplomaticBody(parse(s"<TEI><text><body><p>$body</p></body></text></TEI>"))
    assert(text == Seq.fill(count)("wo-rd word").mkString(" "))
  }
