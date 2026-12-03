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
    def fromAttr(value: String): Mode = value match
      case "narrative" => Narrative
      case "suppress-author" => SuppressAuthor
      case _ => Parenthetical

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

  def cite(mode: Mode, items: Seq[Item]): Xml.Element =
    Xml
      .element(XmlElement.Span)
      .add(CiteClass)
      .set(ModeAttr, mode.attr)
      .setChildren(items.map(itemToElement))

  def listPlaceholder: Xml.Element =
    Xml.element(XmlElement.Div).add(ListClass)

  def toHtmlString(element: Xml.Element): String =
    HtmlXmlWriterConfig.render(element)

  def modeOf(element: Xml.Element): Mode =
    Mode.fromAttr(element.get(ModeAttr).getOrElse("parenthetical"))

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
    token.nonEmpty && token.charAt(0).isLetter && token.forall(c => c.isLetterOrDigit || c == '_' || c == '-' || c == ':')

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
      case Some(first) =>
        val (moreKeys, locatorParts) = parts.drop(1).span: token =>
          !token.exists(_.isWhitespace) && isBibKey(token) && !isLocatorWord(token)
        val keys: Seq[String] = first +: moreKeys
        val locator: Option[String] =
          Option.when(locatorParts.nonEmpty)(locatorParts.mkString(", "))
        keys.dropRight(1).map(key => Item(key)) :+ Item(keys.last, locator)

  def isLocatorWord(token: String): Boolean =
    locatorWords.contains(token.toLowerCase(Locale.ROOT))

  // `p.` is not here: the dot already fails `isBibKey`, so `knuth79, p. 12` stays one key.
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
