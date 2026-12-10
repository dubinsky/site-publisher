package org.podval.tools.publish.markup

import org.podval.xml.{Xml, XmlAttribute}

/** TEI `teiHeader` fields for the collector `document-header` table. Harvested from the raw tree. */
final class DocumentHeader(
  val description: Option[Xml.Element],
  val date: Option[Xml.Element],
  val filedDate: TeiDate.Filing,
  val citationWhen: Option[String],
  val temporalDate: Boolean,
  val authors: Seq[Xml.Element],
  val addressee: Option[Xml.Element],
  val transcribers: Seq[Xml.Element],
  val translators: Seq[Xml.Element],
  val lang: Option[LanguageCode],
  val pbs: Seq[Pb],
  /** Non-whitespace text outside `teiHeader`. A stub of page breaks alone is false. */
  val hasBodyText: Boolean
):
  def isEmpty: Boolean =
    description.isEmpty && date.isEmpty && authors.isEmpty && addressee.isEmpty &&
      transcribers.isEmpty && translators.isEmpty

object DocumentHeader:
  def fromRoot(xml: Xml.Element): DocumentHeader =
    val header: Option[Xml.Element] = child(xml, "teiHeader")
    val titleStmt: Option[Xml.Element] = header.flatMap(child(_, "fileDesc")).flatMap(child(_, "titleStmt"))
    val profileDesc: Option[Xml.Element] = header.flatMap(child(_, "profileDesc"))
    val date: Option[Xml.Element] = profileDesc.flatMap(child(_, "creation")).flatMap(child(_, "date"))
    val (filedDate, citationWhen, temporalDate) =
      date.fold((TeiDate.emptyFiling, Option.empty[String], false))(TeiDate.filed)
    new DocumentHeader(
      description = profileDesc.flatMap(child(_, "abstract")),
      date = date,
      filedDate = filedDate,
      citationWhen = citationWhen,
      temporalDate = temporalDate,
      authors = titleStmt.toSeq.flatMap(children(_, "author")),
      addressee = profileDesc.flatMap(addresseeOf),
      transcribers = editors(titleStmt, "transcriber"),
      translators = editors(titleStmt, "translator"),
      lang = textLang(xml),
      pbs = Pb.harvest(xml),
      hasBodyText = bodyText(xml)
    )

  def harvest(xml: Xml.Element): Option[DocumentHeader] =
    Option.when(xml.isNamed("TEI"))(fromRoot(xml))

  /** True when any non-whitespace text sits outside `teiHeader`. */
  private def bodyText(xml: Xml.Element): Boolean =
    def walk(node: Xml.Node): Boolean =
      node.asElement match
        case Some(el) if el.isNamed("teiHeader") => false
        case Some(el) => el.getChildren.exists(walk)
        case None => node.isCharacters
    xml.getChildren.exists(walk)

  private def textLang(xml: Xml.Element): Option[LanguageCode] =
    textXmlLang(xml).orElse(textBareLang(xml))

  /** `text/@xml:lang` only. `text/@lang` is a second signal, not this value. */
  private[publish] def textXmlLang(xml: Xml.Element): Option[LanguageCode] =
    textAttribute(xml, XmlAttribute.XmlLang)

  /** `text/@lang` only. Not an inner `xml:lang` and not `code/@lang`. */
  private[publish] def textBareLang(xml: Xml.Element): Option[LanguageCode] =
    textAttribute(xml, XmlAttribute.Lang)

  private def textAttribute(xml: Xml.Element, attribute: XmlAttribute): Option[LanguageCode] =
    if !xml.isNamed("TEI") then None
    else LanguageCode.parse(child(xml, "text").flatMap(_.get(attribute)))

  /** `correspAction/@type="received"`, otherwise `persName/@role="addressee"`. */
  private def addresseeOf(profileDesc: Xml.Element): Option[Xml.Element] =
    val actions: Seq[Xml.Element] =
      profileDesc.gather(el => Option.when(el.isNamed("correspAction"))(el)).toSeq
    def persNames(action: Xml.Element): Seq[Xml.Element] =
      action.gather(el => Option.when(el.isNamed("persName"))(el)).toSeq
    val received: Option[Xml.Element] =
      actions.find(isReceived).flatMap(action => persNames(action).headOption)
    val byRole: Option[Xml.Element] =
      actions.flatMap(persNames).find(_.get(XmlAttribute.Role).contains("addressee"))
    received.orElse(byRole)

  private def isReceived(action: Xml.Element): Boolean =
    action.get(XmlAttribute.Type).exists(_.trim.equalsIgnoreCase("received"))

  /** Whole `@role`. A two-word role is neither transcriber nor translator. */
  private[publish] def editorRole(element: Xml.Element, role: String): Boolean =
    element.get(XmlAttribute.Role).contains(role)

  private[publish] def teiFlag(value: Option[String]): Boolean =
    value.exists: v =>
      val t: String = v.trim
      t == "true" || t == "1"

  private def editors(titleStmt: Option[Xml.Element], role: String): Seq[Xml.Element] =
    titleStmt.toSeq.flatMap(children(_, "editor")).filter(editorRole(_, role))

  private def children(element: Xml.Element, name: String): Seq[Xml.Element] =
    element.childElements.filter(_.isNamed(name)).toSeq

  private def child(element: Xml.Element, name: String): Option[Xml.Element] =
    children(element, name).headOption
