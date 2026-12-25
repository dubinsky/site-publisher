package org.podval.tools.publish.markup

import org.podval.metadata.Language
import org.podval.tools.publish.util.{Files, Strings}
import org.podval.xml.{CssClass, Xml, XmlAttribute, XmlElement}
import java.util.Locale

/** Markup-neutral PDF embed IR. CSS styles only these classes.
  * Wrapper `div.pdf-embed`: `<object type="application/pdf">` (inner fallback link)
  * plus a sibling `p.pdf-embed-link` that survives print. */
object PdfEmbed:
  object Class extends CssClass("pdf-embed")
  object LinkClass extends CssClass("pdf-embed-link")

  private val HeightVar: String = "--pdf-embed-height"
  private val PdfType: String = "application/pdf"
  private val heightDigits = raw"(\d+)".r
  private val heightPx = raw"(\d+)[pP][xX]".r

  def is(element: Xml.Element): Boolean =
    element.isElement(XmlElement.Div) && element.has(Class)

  def fromRef(
    target: WikiLink.Target,
    element: Xml.Element,
    errorReporter: PageErrorReporter = PageErrorReporter.Silent
  ): Xml.Element =
    val params: Map[String, String] = parseParams(target.fragment)
    val src: String = params.get("page").flatMap(page => parsePage(page, errorReporter))
      .map(page => s"${target.path}#page=$page")
      .getOrElse(target.path)
    val label: String = target.title.getOrElse(WikiLink.embedLabel(element, target.path))
    make(src, label, params.get("height"), errorReporter)

  def make(
    src: String,
    label: String,
    height: Option[String] = None,
    errorReporter: PageErrorReporter = PageErrorReporter.Silent
  ): Xml.Element =
    val href: String = src
    val text: String = Option(label).map(_.trim).filter(_.nonEmpty).getOrElse(src)
    given Language.Spec = errorReporter.languageSpec
    val objectElement: Xml.Element = Xml
      .element("object")
      .set("data", href)
      .set(XmlAttribute.Type, PdfType)
      .set("aria-label", text)
      .setChildren(Seq(openLink(href, text)))
    val sibling: Xml.Element = Xml.element(XmlElement.P).add(LinkClass).setChildren(Seq(openLink(href, text)))
    val wrapper: Xml.Element = Xml.element(XmlElement.Div).add(Class).setChildren(Seq(objectElement, sibling))
    height.map(_.trim).filter(_.nonEmpty).flatMap(cssHeight(_, errorReporter)).fold(wrapper): css =>
      wrapper.set("style", s"$HeightVar: $css")

  def normalize(
    element: Xml.Element,
    errorReporter: PageErrorReporter = PageErrorReporter.Silent
  ): Xml.Element =
    if is(element) then element
    else
      element.setChildren(element.getChildren.map: node =>
        node.asElement.filter(isPdfObject) match
          case Some(obj) => fromObject(obj, errorReporter)
          case None => node
      )

  private def isPdfObject(element: Xml.Element): Boolean =
    element.isElement(XmlElement.Object) && (
      element.get(XmlAttribute.Type).exists(_.toLowerCase(Locale.ROOT).contains("pdf")) ||
      element.get("data").exists(data =>
        val path: String = Strings.splitFirst(data, '#')._1
        path.toLowerCase(Locale.ROOT).endsWith(".pdf")
      )
    )

  private def fromObject(element: Xml.Element, errorReporter: PageErrorReporter): Xml.Element =
    val src: String = element.get("data").filter(_.nonEmpty).getOrElse("")
    val label: String = element
      .get("aria-label")
      .orElse(element.get(XmlAttribute.Title))
      .filter(_.nonEmpty)
      .getOrElse(Files.lastSegment(Strings.splitFirst(src, '#')._1))
    val height: Option[String] = element.get("height")
    make(src, label, height, errorReporter)

  private def openLink(href: String, label: String)(using Language.Spec): Xml.Element =
    Xml.element(XmlElement.A).set(XmlAttribute.Href, href).setText(Messages.text("pdf.open", "label" -> label))

  private def parseParams(fragment: Option[String]): Map[String, String] =
    fragment.toList
      .flatMap(_.split('&').toList)
      .map(_.trim)
      .filter(_.nonEmpty)
      .flatMap: part =>
        val (key: String, value: Option[String]) = Strings.splitFirst(part, '=')
        value.map(_.trim).filter(_.nonEmpty).map(key.trim.toLowerCase(Locale.ROOT) -> _)
      .toMap

  private def parsePage(raw: String, errorReporter: PageErrorReporter): Option[String] =
    raw.toIntOption.filter(_ > 0).map(_.toString).orElse:
      errorReporter.error(PageErrorKind.InvalidAttribute, s"invalid PDF page '$raw'")
      None

  private def cssHeight(raw: String, errorReporter: PageErrorReporter): Option[String] =
    val digits: Option[String] = raw match
      case heightDigits(n) => Some(n)
      case heightPx(n) => Some(n)
      case _ => None
    digits.flatMap(_.toIntOption.filter(_ > 0)).map(n => s"${n}px").orElse:
      errorReporter.error(PageErrorKind.InvalidAttribute, s"invalid PDF height '$raw'")
      None
