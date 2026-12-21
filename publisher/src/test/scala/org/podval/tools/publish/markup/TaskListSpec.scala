package org.podval.tools.publish.markup

import org.asciidoctor.Asciidoctor
import org.podval.xml.{HtmlXmlWriterConfig, Xml, XmlParser, XmlElement}
import org.scalatest.funsuite.AnyFunSuite
import java.io.File

final class TaskListSpec extends AnyFunSuite:
  private lazy val asciidoctor: Asciidoctor =
    val result: Asciidoctor = Asciidoctor.Factory.create()
    AsciiDocCiteExtension.register(result)
    result

  private def render(element: Xml.Element): String = HtmlXmlWriterConfig.render(element)

  private def parse(xml: String): Xml.Element = XmlParser.parseXml(xml).toOption.get

  private def fromMarkdown(source: String): Xml.Element =
    MarkdownMarkup.process(
      parse(MarkdownMarkup.xmlContent(source, File("t.md"))),
      PageErrorReporter.Silent
    ).body

  private def fromAsciiDoc(source: String): Xml.Element =
    AsciiDocMarkup.process(
      parse(AsciiDocMarkup.convert(source, File("t.adoc").getAbsoluteFile, asciidoctor)),
      PageErrorReporter.Silent
    ).body

  private def assertTaskList(xml: Xml.Element, dumped: String): Unit =
    assert(dumped.contains("""class="task-list""""), dumped)
    assert(dumped.contains("""class="task-list-item""""), dumped)
    assert(dumped.contains("task-list-item-checkbox"), dumped)
    assert(dumped.contains("""type="checkbox""""), dumped)
    assert(dumped.contains("""disabled="disabled""""), dumped)
    assert(dumped.contains("""readonly="readonly""""), dumped)
    assert(!dumped.contains("""class="checklist""""), dumped)
    val items: Seq[Xml.Element] = xml.childElements
      .filter(el => el.isElement(XmlElement.Ul) || el.isElement(XmlElement.Ol))
      .flatMap(_.childElements.filter(_.has(TaskList.ItemClass)))
      .toSeq
    assert(items.size == 2, dumped)
    val boxes: Seq[Xml.Element] = items.flatMap(_.childElements.filter(_.has(TaskList.CheckboxClass)))
    assert(boxes.size == 2, dumped)
    assert(boxes.head.get("checked").isEmpty, dumped)
    assert(boxes(1).get("checked").contains("checked"), dumped)

  test("Markdown - [ ] / - [x] become task-list IR") {
    val xml: Xml.Element = fromMarkdown(
      """- [ ] open
        |- [x] done
        |""".stripMargin
    )
    val dumped: String = render(xml)
    assertTaskList(xml, dumped)
    assert(!dumped.contains("&nbsp;"), dumped)
    assert(!dumped.contains("&amp;nbsp;"), dumped)
  }

  test("AsciiDoc * [ ] / * [x] become task-list IR") {
    val xml: Xml.Element = fromAsciiDoc(
      """* [ ] open
        |* [x] done
        |""".stripMargin
    )
    assertTaskList(xml, render(xml))
  }

  test("Markdown convert is identity on IR") {
    val xml: Xml.Element = fromMarkdown("- [x] done\n")
    val again: Xml.Element = MarkdownMarkup.convert(xml)
    assert(render(again) == render(xml))
  }

  test("Markdown mixed task and plain items") {
    val xml: Xml.Element = fromMarkdown(
      """- [ ] open
        |- plain
        |- [x] done
        |""".stripMargin
    )
    assertMixed(xml, render(xml))
  }

  test("AsciiDoc mixed task and plain items") {
    val xml: Xml.Element = fromAsciiDoc(
      """* [ ] open
        |* plain
        |* [x] done
        |""".stripMargin
    )
    assertMixed(xml, render(xml))
  }

  private def assertMixed(xml: Xml.Element, dumped: String): Unit =
    val lists: Seq[Xml.Element] = xml.gather( element =>
      Option.when(element.isElement(XmlElement.Ul) || element.isElement(XmlElement.Ol))(element)
    ).toSeq
    val list: Xml.Element = lists.find(_.has(TaskList.ListClass)).getOrElse:
      throw new AssertionError(s"no task-list: $dumped")
    val lis: Seq[Xml.Element] = list.childElements.filter(_.isElement(XmlElement.Li)).toSeq
    assert(lis.size == 3, dumped)
    assert(lis(0).has(TaskList.ItemClass), dumped)
    assert(!lis(1).has(TaskList.ItemClass), dumped)
    assert(lis(2).has(TaskList.ItemClass), dumped)
    assert(lis(1).getText.contains("plain"), dumped)
    val boxes: Seq[Xml.Element] = lis.flatMap(_.childElements.filter(_.has(TaskList.CheckboxClass)))
    assert(boxes.size == 2, dumped)
    assert(boxes.head.get("checked").isEmpty, dumped)
    assert(boxes(1).get("checked").contains("checked"), dumped)

  test("HTML that is already IR is unchanged by HtmlMarkup.process") {
    val ir: Xml.Element = parse(
      """<div><ul class="task-list"><li class="task-list-item"><input type="checkbox" class="task-list-item-checkbox" disabled="disabled" checked="checked"/>done</li></ul></div>"""
    )
    val processed: Xml.Element = HtmlMarkup.process(ir, PageErrorReporter.Silent).body
    val dumped: String = render(processed)
    assert(dumped.contains("""class="task-list""""), dumped)
    assert(dumped.contains("""class="task-list-item""""), dumped)
    assert(dumped.contains("task-list-item-checkbox"), dumped)
    assert(dumped.contains("""checked="checked""""), dumped)
  }
