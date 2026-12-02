package org.podval.tools.publish.markup

import org.podval.xml.{CssClass, Xml, XmlAttribute, XmlElement}

final class Tip(prefix: String):
  object RefClass extends CssClass(s"$prefix-ref")
  object TipClass extends CssClass(s"$prefix-tip")

  /** Wrap the link and tip as siblings in `span.{prefix}-ref` (CSS hover target).
    * `aria-describedby` stays on the `<a>`.
    * `chrome` is `lang` and `dir` on the tip. Without it the tip inherits the document direction,
    * and a trailing period opens the next line. */
  def attachTip(
    link: Xml.Element,
    definition: Xml.Nodes,
    chrome: Option[(String, String)] = None
  ): Xml.Element =
    var tip: Xml.Element = Xml
      .element(XmlElement.Span)
      .add(TipClass)
      .setChildren(definition)
    chrome.foreach: (code, dir) =>
      tip = tip.set(XmlAttribute.Lang, code).set("dir", dir)
    var wrappedLink: Xml.Element = link
    link.getId.foreach: id =>
      val tipId: String = s"$id-tip"
      tip = tip.setId(tipId).set(XmlAttribute.Role, "tooltip")
      wrappedLink = wrappedLink.set("aria-describedby", tipId)
    Xml
      .element(XmlElement.Span)
      .add(RefClass)
      .setChildren(Seq(wrappedLink, tip))

  def isRef(element: Xml.Element): Boolean = element.has(RefClass)

  def isTip(node: Xml.Node): Boolean =
    node.asElement.exists(_.has(TipClass))

object Tip:
  /** `lang` and `dir` when the tip's language differs from the page it sits on.
    * Direction is `Footnote.contentDir`, the same split as `base.css`. */
  def chrome(tipLang: String, hostLang: String): Option[(String, String)] =
    Option.when(tipLang != hostLang)((tipLang, Footnote.contentDir(tipLang)))
