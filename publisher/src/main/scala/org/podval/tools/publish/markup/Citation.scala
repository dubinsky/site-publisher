package org.podval.tools.publish.markup

import org.podval.xml.{CssClass, HtmlXmlWriterConfig, Xml, XmlAttribute, XmlElement}
import java.util.Locale

object Citation:
  object CiteClass extends CssClass("citation")
  object ItemClass extends CssClass("citation-item")
  object ListClass extends CssClass("bibliography")
  object UnresolvedClass extends CssClass("unresolved-citation")

  private object ModeAttr extends XmlAttribute("data-mode")
  private object KeyAttr extends XmlAttribute("data-key")
  private object LocatorAttr extends XmlAttribute("data-locator")

  enum Mode derives CanEqual:
    case Parenthetical, Narrative, SuppressAuthor
    def attr: String = this match
      case Parenthetical => "parenthetical"
      case Narrative => "narrative"
      case SuppressAuthor => "suppress-author"

  object Mode:
    def parse(value: String): Either[String, Mode] = value match
      case "parenthetical" => Right(Parenthetical)
      case "narrative" => Right(Narrative)
      case "suppress-author" => Right(SuppressAuthor)
      case unknown => Left(unknown)

  final class Item(
    val key: String,
    val locator: Option[String] = None
  )

  def isCite(element: Xml.Element): Boolean = element.has(CiteClass)
  def isList(element: Xml.Element): Boolean = element.isElement(XmlElement.Div) && element.has(ListClass)
  /** Empty `div.bibliography` for citeproc to fill. Native lists are `ul` / `listBibl`, not this. */
  def isPlaceholder(element: Xml.Element): Boolean =
    isList(element) && element.getChildren.forall(_.isWhitespace)

  def entryId(key: String): String = s"bibl-$key"
  def entryHref(key: String): String = s"#${entryId(key)}"

  def entryIds(list: Xml.Element, isEntry: Xml.Element => Boolean): Seq[String] =
    list.childElements.filter(isEntry).flatMap(_.xmlId).toSeq

  def cite(mode: Mode, items: Seq[Item]): Xml.Element =
    Xml
      .element(XmlElement.Span)
      .add(CiteClass)
      .set(ModeAttr, mode.attr)
      .setChildren(items.map(itemToElement))

  def listPlaceholder: Xml.Element =
    Xml.element(XmlElement.Div).add(ListClass)

  def markList(
    element: Xml.Element,
    isEntry: Xml.Element => Boolean,
    markEntry: Xml.Element => Xml.Element
  ): Xml.Element =
    val children: Xml.Nodes = element.getChildren.map: node =>
      node.asElement.filter(isEntry) match
        case Some(entry) => markEntry(entry)
        case None => node
    element.add(ListClass).setChildren(children)

  def toHtmlString(element: Xml.Element): String =
    HtmlXmlWriterConfig.render(element)

  def modeOf(element: Xml.Element): Either[String, Mode] =
    element.get(ModeAttr) match
      case None => Right(Mode.Parenthetical)
      case Some(value) => Mode.parse(value)

  def itemsOf(element: Xml.Element): Seq[Item] =
    element.childElements
      .filter(_.has(ItemClass))
      .map: item =>
        Item(
          key = item.get(KeyAttr).getOrElse(""),
          locator = item.get(LocatorAttr).filter(_.nonEmpty)
        )
      .filter(_.key.nonEmpty)

  def gather(xml: Xml.Element): Seq[Xml.Element] =
    xml.elements(isCite)

  def isBibKey(token: String): Boolean =
    token.nonEmpty && token.charAt(0).isLetter && token.forall: c =>
      c.isLetterOrDigit || c == '_' || c == '-' || c == ':' || c == '.' || c == '/' || c == '+'

  def parseKeyLocator(raw: String): Option[Item] =
    val (keyRaw, after) = raw.span(_ != ',')
    val key: String = keyRaw.trim
    if !isBibKey(key) then None
    else if after.isEmpty then Some(Item(key))
    else
      val locator: String = after.drop(1).trim
      Some(Item(key, Option.when(locator.nonEmpty)(locator)))

  /**
   * AsciiDoc `cite:[key]`, `cite:[key, 33]`, `cite:[key1, key2]`.
   * A later locator word is not another key, so `preface` is a locator and `lamport94` stays a key.
   */
  def parseAsciiDocList(raw: String): Seq[Item] =
    val parts: Seq[String] = raw.split(',').toSeq.map(_.trim).filter(_.nonEmpty)
    parts.headOption match
      case None => Seq.empty
      case Some(first) if !isBibKey(first) => Seq.empty
      case Some(first) =>
        val (moreKeys, locatorParts) = parts.drop(1).span: token =>
          !token.exists(_.isWhitespace) && isBibKey(token) && !isLocatorWord(token)
        val keys: Seq[String] = first +: moreKeys
        val locator: Option[String] =
          Option.when(locatorParts.nonEmpty)(locatorParts.mkString(", "))
        keys.dropRight(1).map(key => Item(key)) :+ Item(keys.last, locator)

  def isLocatorWord(token: String): Boolean =
    val lower: String = token.toLowerCase(Locale.ROOT)
    locatorWords.contains(lower) || locatorWords.exists(word => lower.startsWith(word + "."))

  // `p.` and `p.12` are locator words with a trailing dot, so `knuth79, p. 12` stays one key.
  private val locatorWords: Set[String] = Set(
    "p", "pp", "page", "pages",
    "chapter", "chap",
    "preface", "introduction", "appendix",
    "note",
    "figure", "fig",
    "volume", "vol",
    "line", "lines",
    "section", "sec",
    "paragraph", "para",
    "book", "part",
    "folio", "fol",
    "verse",
    "column", "col",
    "loc"
  )

  private def itemToElement(item: Item): Xml.Element =
    Xml
      .element(XmlElement.Span)
      .add(ItemClass)
      .set(KeyAttr, item.key)
      .set(LocatorAttr, item.locator)
