package org.podval.tools.publish.markup

import org.podval.xml.{Xml, XmlElement}
import java.util.Locale

private[markup] object DialectConvert:
  def process(
    xml: Xml.Element,
    titleOf: Xml.Element => Option[Xml.Element],
    convertTitle: Xml.Element => Xml.Element,
    strip: (Xml.Element, Xml.Element) => Xml.Element,
    prepare: Xml.Element => Xml.Element,
    walk: Xml.Element => Xml.Element,
    markHead: Xml.Element => Xml.Element
  ): Markup.Processed =
    val rawTitle: Option[Xml.Element] = titleOf(xml)
    val title: Option[Xml.Element] = rawTitle.map(convertTitle)
    val stripped: Xml.Element = rawTitle.fold(xml)(strip(xml, _))
    val prepared: Xml.Element = prepare(stripped)
    Markup.Processed(markHead(walk(prepared)), title)

private[publish] object LanguageClass:
  val prefix: String = "language"
  val mermaid: String = "mermaid"
  val mermaidClass: String = s"$prefix-$mermaid"
  val query: String = "query"
  val tasks: String = "tasks"

  enum Block derives CanEqual:
    case Inline, WhenNewline, Always

  def of(element: Xml.Element, raw: Option[String]): Xml.Element =
    raw.fold(element): name =>
      val cls: String = s"$prefix-${name.toLowerCase(Locale.ROOT)}"
      if element.hasClass(cls) then element else element.addClass(cls)

  def coded(element: Xml.Element, language: Option[String], block: Block): Xml.Element =
    val code: Xml.Element = of(element, language)
    block match
      case Block.Inline => code
      case Block.Always => Xml.element(XmlElement.Pre).setChildren(Seq(code))
      case Block.WhenNewline =>
        if code.getText.contains('\n') then Xml.element(XmlElement.Pre).setChildren(Seq(code))
        else code
