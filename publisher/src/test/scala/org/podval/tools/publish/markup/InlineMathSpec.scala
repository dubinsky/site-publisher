package org.podval.tools.publish.markup

import org.podval.xml.{Xml, XmlElement}
import org.scalatest.funsuite.AnyFunSuite

final class InlineMathSpec extends AnyFunSuite:
  test("leaves prose dollar amounts unchanged") {
    assert(InlineMath.convertText("$5 and $10") == "$5 and $10")
    assert(InlineMath.convertText("($4.15)") == "($4.15)")
    assert(InlineMath.convertText("$5-$10") == "$5-$10")
    assert(InlineMath.convertText("Cost is $290 today, $300 tomorrow.") == "Cost is $290 today, $300 tomorrow.")
  }

  test("rewrites valid inline math to backslash-paren delimiters") {
    assert(InlineMath.convertText("$x$") == """\(x\)""")
    assert(InlineMath.convertText("Let $a_i + b_i$ be finite.") == """Let \(a_i + b_i\) be finite.""")
    assert(InlineMath.convertText("$a$ and $b$") == """\(a\) and \(b\)""")
  }

  test("leaves whitespace-padded dollars, escaped dollars, and display math untouched") {
    assert(InlineMath.convertText("$ not math $") == "$ not math $")
    assert(InlineMath.convertText("""\$x$""") == """\$x$""")
    assert(InlineMath.convertText("""$x\$""") == """$x\$""")
    assert(InlineMath.convertText("$$a_i + b_i$$") == "$$a_i + b_i$$")
    assert(InlineMath.convertText("$$a + b$$ and $x$") == """$$a + b$$ and \(x\)""")
  }

  test("skips code, pre, script, style, and textarea elements") {
    for tag <- Seq("code", "pre", "script", "style", "textarea") do
      val el: Xml.Element = Xml.element("div").setChildren(Seq(
        Xml.element(tag).setChildren(Seq(Xml.text("$x$"))),
        Xml.element(XmlElement.P).setChildren(Seq(Xml.text("$y$")))
      ))
      val converted: Xml.Element = InlineMath.convert(el)
      assert(converted.childElements.head.getText == "$x$", tag)
      assert(converted.childElements(1).getText == """\(y\)""", tag)
  }

  test("converts inline math inside tips consistently with body text") {
    val link: Xml.Element = Xml.element(XmlElement.A).setChildren(Seq(Xml.text("$t$")))
    val withTip: Xml.Element = Footnote.tip.attachTip(link, Seq(Xml.text("$x$ and $5 and $10")))
    val root: Xml.Element = Xml.element(XmlElement.Div).setChildren(Seq(
      Xml.element(XmlElement.P).setChildren(Seq(Xml.text("$a$ "), withTip))
    ))
    val converted: Xml.Element = InlineMath.convert(root)
    val p: Xml.Element = converted.childElements.head
    assert(p.getChildren.head.asText.contains("""\(a\) """))
    val tipSpan: Xml.Element = p.childElements.head.childElements(1)
    assert(tipSpan.getText == """\(x\) and $5 and $10""")
  }
