package org.podval.tools.publish.markup

import org.podval.xml.Xml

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

private[markup] object LanguageClass:
  def of(element: Xml.Element, raw: Option[String]): Xml.Element =
    raw.fold(element): name =>
      val cls: String = s"language-${name.toLowerCase}"
      if element.hasClass(cls) then element else element.addClass(cls)
