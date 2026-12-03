package org.podval.tools.publish.markup

import org.podval.xml.{Xml, XmlParser}
import org.scalatest.funsuite.AnyFunSuite

final class DialectRewriteSpec extends AnyFunSuite:
  private def parse(xml: String): Xml.Element = XmlParser.parseXml(xml).toOption.get

  private def emitted(rewrite: Xml.Rewrite): Xml.Element = rewrite match
    case Xml.Rewrite.Emit(Seq(node)) =>
      node.asElement.getOrElse(fail(s"expected an element, got $node"))
    case other =>
      fail(s"expected Emit of one element, got $other")

  test("convertCode wraps in pre only after a converter adds data-seen") {
    val code: Xml.Element = Xml.element("code").setText("x")
    def markSeen(element: Xml.Element): Xml.Element = element.set("data-seen", "1")
    def wrapIfSeen(element: Xml.Element): Option[Xml.Nodes] =
      if element.get("data-seen").contains("1") then
        Some(Seq(Xml.element("pre").setChildren(Seq(element))))
      else
        None

    val out: Xml.Element = emitted(DialectRewrite.walk(
      converted = code,
      parent = None,
      rewriteChild = element => Xml.Rewrite.Emit(Seq(element)),
      emitWhole = _ => None,
      converters = Seq(markSeen),
      convertCode = wrapIfSeen,
      ifNotCode = Seq(_)
    ))
    assert(out.isNamed("pre"))
    assert(out.childElements.size == 1)
    val inner: Xml.Element = out.childElements.head
    assert(inner.isNamed("code"))
    assert(inner.get("data-seen").contains("1"))
    assert(inner.getText == "x")
  }

  test("Keep is walked so a second visit renames x to y") {
    val xml: Xml.Element = parse("<div><wrap><x/></wrap></div>")
    var seen: Seq[String] = Seq.empty
    def rewriteChild(element: Xml.Element): Xml.Rewrite =
      seen = seen :+ element.getName.qName
      if element.isNamed("x") then Xml.Rewrite.Keep(element.rename("y"))
      else Xml.Rewrite.Keep(element)

    val out: Xml.Element = emitted(DialectRewrite.walk(
      converted = xml,
      parent = None,
      rewriteChild = rewriteChild,
      emitWhole = _ => None,
      converters = Seq.empty,
      convertCode = _ => None,
      ifNotCode = Seq(_)
    ))
    assert(seen == Seq("wrap", "x"))
    assert(out.isNamed("div"))
    val wrap: Xml.Element = out.childElements.head
    assert(wrap.isNamed("wrap"))
    assert(wrap.childElements.map(_.getName.qName) == Seq("y"))
  }

  test("Replace of span containing inner is walked") {
    val xml: Xml.Element = parse("<p><note/></p>")
    var seen: Seq[String] = Seq.empty
    def rewriteChild(element: Xml.Element): Xml.Rewrite =
      seen = seen :+ element.getName.qName
      if element.isNamed("note") then
        Xml.Rewrite.Replace(Seq(Xml.element("span", Seq.empty, Seq(Xml.element("inner")))))
      else if element.isNamed("inner") then
        Xml.Rewrite.Keep(element.rename("done"))
      else
        Xml.Rewrite.Keep(element)

    val out: Xml.Element = emitted(DialectRewrite.walk(
      converted = xml,
      parent = None,
      rewriteChild = rewriteChild,
      emitWhole = _ => None,
      converters = Seq.empty,
      convertCode = _ => None,
      ifNotCode = Seq(_)
    ))
    assert(seen == Seq("note", "span", "inner"))
    assert(out.isNamed("p"))
    val span: Xml.Element = out.childElements.head
    assert(span.isNamed("span"))
    assert(span.childElements.map(_.getName.qName) == Seq("done"))
  }

  test("Emit of span containing inner is not walked") {
    val xml: Xml.Element = parse("<p><note/></p>")
    var seen: Seq[String] = Seq.empty
    def rewriteChild(element: Xml.Element): Xml.Rewrite =
      seen = seen :+ element.getName.qName
      if element.isNamed("note") then
        Xml.Rewrite.Emit(Seq(Xml.element("span", Seq.empty, Seq(Xml.element("inner")))))
      else if element.isNamed("inner") then
        Xml.Rewrite.Keep(element.rename("done"))
      else
        Xml.Rewrite.Keep(element)

    val out: Xml.Element = emitted(DialectRewrite.walk(
      converted = xml,
      parent = None,
      rewriteChild = rewriteChild,
      emitWhole = _ => None,
      converters = Seq.empty,
      convertCode = _ => None,
      ifNotCode = Seq(_)
    ))
    assert(seen == Seq("note"))
    assert(out.isNamed("p"))
    val span: Xml.Element = out.childElements.head
    assert(span.isNamed("span"))
    assert(span.childElements.map(_.getName.qName) == Seq("inner"))
  }
