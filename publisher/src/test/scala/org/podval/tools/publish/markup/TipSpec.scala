package org.podval.tools.publish.markup

import org.podval.tools.publish.TempSite
import org.podval.tools.publish.util.IdGenerator
import org.podval.xml.{Xml, XmlAttribute, XmlElement, XmlParser}
import org.scalatest.funsuite.AnyFunSuite

final class TipSpec extends AnyFunSuite:
  test("tips without link ids get generated ids, role=tooltip, and aria-describedby") {
    val ids: IdGenerator = IdGenerator("_tip")
    val a: Xml.Element = TeiGap.convert(
      XmlParser.parseXmlOrThrow("""<gap reason="illegible"/>"""),
      PageErrorReporter.Silent,
      Some(ids)
    )
    val b: Xml.Element = TeiGap.convert(
      XmlParser.parseXmlOrThrow("""<gap reason="lost"/>"""),
      PageErrorReporter.Silent,
      Some(ids)
    )
    val tipA: Xml.Element = a.childElements(1)
    val tipB: Xml.Element = b.childElements(1)
    assert(tipA.getId.contains("_tip1"))
    assert(tipB.getId.contains("_tip2"))
    assert(tipA.get(XmlAttribute.Role).contains("tooltip"))
    assert(tipB.get(XmlAttribute.Role).contains("tooltip"))
    assert(a.childElements.head.get("aria-describedby").contains("_tip1"))
    assert(b.childElements.head.get("aria-describedby").contains("_tip2"))
  }

  test("TEI gap, unclear, hand, and date tips get unique aria-describedby ids across transclusion") {
    val teiDoc: String =
      """<TEI xmlns="http://www.tei-c.org/ns/1.0">
        |  <teiHeader><fileDesc><titleStmt><title>Source</title></titleStmt></fileDesc>
        |    <profileDesc><handNote xml:id="h1" medium="ink">scribe</handNote></profileDesc>
        |  </teiHeader>
        |  <text><body>
        |    <p>Text <gap reason="lost"/> <unclear cert="low">x</unclear>
        |      <hi hand="#h1">y</hi> <date when="1800-01-01">1800</date></p>
        |  </body></text>
        |</TEI>""".stripMargin
    TempSite.withSite(Map(
      "_site_config.yml" ->
        """title: Tip Fixture
          |description: Tip aria-describedby tests
          |domain: tip.test
          |author: Test
          |email: test@tip.test
          |""".stripMargin,
      "index.md" -> "---\ntitle: Home\n---\nHome.\n",
      "source.xml" -> teiDoc,
      "host.md" -> "---\ntitle: Host\n---\n\n![[source]]\n\n![[source]]\n"
    )): (site, target) =>
      val html: String = TempSite.html(target, "host.html")
      val rendered: Xml.Element = site.pages.pages.find(_.title == "Host").get.content.get
        .markupContent(sectionId = None, isTerminal = true).get
      val tips: Seq[Xml.Element] = rendered.gather(el => Option.when(PlainText.isTip(el))(el)).toSeq
      assert(tips.size == 8, s"expected 4 tips x 2 transclusions, got ${tips.size}\n$html")
      val tipIds: Seq[String] = tips.flatMap(_.getId)
      assert(tipIds.size == tips.size, s"some tips missing id: $tips")
      assert(tipIds.distinct.size == tipIds.size, s"duplicate tip ids: $tipIds")
      assert(tips.forall(_.get(XmlAttribute.Role).contains("tooltip")), s"missing role=tooltip: $tips")
      val described: Set[String] =
        rendered.gather(el => el.get("aria-describedby")).toSet
      assert(tipIds.forall(described.contains), s"aria-describedby mismatch: ids=$tipIds described=$described")
      assert(PlainText.visible(rendered, skipNotes = true, skipTips = true).contains("Text"))
      assert(!PlainText.visible(rendered, skipNotes = true, skipTips = true).contains("lost"))
  }

  test("nested tips inside a footnote body get distinct ids in the hover tip copy") {
    val xml: Xml.Element = TeiMarkup.process(
      XmlParser.parseXmlOrThrow(
        """<TEI xmlns="http://www.tei-c.org/ns/1.0">
          |  <teiHeader><fileDesc><titleStmt><title>T</title></titleStmt></fileDesc></teiHeader>
          |  <text><body>
          |    <p>See<note place="end">On <date when="1800-04-23">23 Apr 1800</date></note>.</p>
          |  </body></text>
          |</TEI>""".stripMargin
      ),
      PageErrorReporter.Silent
    ).body
    val finished: Xml.Element = Footnote.finish(xml, PageErrorReporter.Silent)
    val tips: Seq[Xml.Element] = finished.gather(el => Option.when(PlainText.isTip(el))(el)).toSeq
    val tipIds: Seq[String] = tips.flatMap(_.getId)
    assert(tipIds.size == 3, s"expected footnote tip + 2 date tips: $tipIds")
    assert(tipIds.distinct.size == tipIds.size, s"duplicate tooltip ids: $tipIds")
    val described: Set[String] = finished.gather(el => el.get("aria-describedby")).toSet
    assert(tipIds.forall(described.contains), s"aria-describedby mismatch: ids=$tipIds described=$described")
  }
