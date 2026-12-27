package org.podval.tools.publish.markup

import org.podval.xml.{Xml, XmlElement, XmlParser}
import org.scalatest.funsuite.AnyFunSuite

final class TableScrollSpec extends AnyFunSuite:
  private val isLayout: Xml.Element => Boolean = el =>
    el.isElement(XmlElement.Table) && !el.hasClass("collection-index") && !el.hasClass("document-header")

  test("wraps layout tables in div.table-scroll") {
    val root: Xml.Element = XmlParser.parseXmlOrThrow("<div><table><tr><td>A</td></tr></table></div>")
    val wrapped: Xml.Element = TableScroll.wrap(root, isLayout)
    assert(wrapped.childElements.size == 1)
    assert(wrapped.childElements.head.has(TableScroll.Class))
    assert(wrapped.childElements.head.childElements.head.isElement(XmlElement.Table))
  }

  test("skips already-wrapped tables, non-layout tables, and tables inside tips") {
    val root: Xml.Element = XmlParser.parseXmlOrThrow(
      """<div>
        |  <div class="table-scroll"><table><tr><td>Wrapped</td></tr></table></div>
        |  <table class="collection-index"><tr><td>Index</td></tr></table>
        |  <table class="document-header"><tr><td>Header</td></tr></table>
        |  <span class="date-tip"><table><tr><td>Tip</td></tr></table></span>
        |</div>""".stripMargin
    )
    val wrapped: Xml.Element = TableScroll.wrap(root, isLayout)
    val scrolls: Seq[Xml.Element] = wrapped.gather(el => Option.when(el.has(TableScroll.Class))(el)).toSeq
    assert(scrolls.size == 1, s"expected only the pre-existing wrapper: $scrolls")
    assert(!scrolls.head.childElements.head.has(TableScroll.Class))
  }
