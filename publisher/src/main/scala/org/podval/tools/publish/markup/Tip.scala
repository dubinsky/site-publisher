package org.podval.tools.publish.markup

import org.podval.tools.publish.util.IdGenerator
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
    chrome: Option[(String, String)] = None,
    tipIds: Option[IdGenerator] = None
  ): Xml.Element =
    var tip: Xml.Element = Xml
      .element(XmlElement.Span)
      .add(TipClass)
    chrome.foreach: (code, dir) =>
      tip = tip.set(XmlAttribute.Lang, code).set("dir", dir)
    var wrappedLink: Xml.Element = link
    val tipIdOpt: Option[String] =
      link.getId.filter(_.nonEmpty).map(id => s"$id-tip")
        .orElse(tipIds.map(_.generate()))
    val children: Xml.Nodes = tipIdOpt match
      case Some(tipId) =>
        tip = tip.setId(tipId).set(XmlAttribute.Role, "tooltip")
        wrappedLink = wrappedLink.set("aria-describedby", tipId)
        Tip.prefixNestedTipIds(definition, s"$tipId-")
      case None =>
        definition
    tip = tip.setChildren(children)
    Xml
      .element(XmlElement.Span)
      .add(RefClass)
      .setChildren(Seq(wrappedLink, tip))

  def isRef(element: Xml.Element): Boolean = element.has(RefClass)

  def isTip(node: Xml.Node): Boolean =
    node.asElement.exists(_.has(TipClass))

object Tip:
  /** Comparison and direction use the catalog token. */
  def chrome(tip: LanguageCode, host: LanguageCode): Option[(String, String)] =
    Option.when(tip.code != host.code):
      val token: LanguageCode = LanguageCode.parseToken(tip.code)
      (token.authored, token.direction)

  /** Prefix tip ids and matching `aria-describedby` tokens inside copied tip bodies
    * (footnotes, glossary definitions, citations) so they do not duplicate ids in the
    * authoritative list elsewhere on the page. */
  private[markup] def prefixNestedTipIds(nodes: Xml.Nodes, prefix: String): Xml.Nodes =
    def collect(node: Xml.Node): Set[String] = node.asElement match
      case None => Set.empty
      case Some(el) =>
        val own: Set[String] =
          if PlainText.isTip(el) then el.getId.filter(_.nonEmpty).toSet else Set.empty
        own ++ el.getChildren.flatMap(collect).toSet
    val nestedIds: Set[String] = nodes.flatMap(collect).toSet
    if nestedIds.isEmpty then nodes
    else
      def rewrite(node: Xml.Node): Xml.Node = node.asElement match
        case None => node
        case Some(el) =>
          var updated: Xml.Element = el
          if PlainText.isTip(updated) then
            updated.getId.filter(nestedIds.contains).foreach: id =>
              updated = updated.setId(prefix + id)
          updated.get("aria-describedby").foreach: value =>
            val rewritten: String = value.split(' ').toSeq.map: token =>
              val trimmed: String = token.trim
              if nestedIds.contains(trimmed) then prefix + trimmed else trimmed
            .mkString(" ")
            if rewritten != value then updated = updated.set("aria-describedby", rewritten)
          updated.setChildren(updated.getChildren.map(rewrite))
      nodes.map(rewrite)
