package org.podval.tools.publish.page

import org.podval.tools.publish.markup.{DocumentHeader, LanguageCode, TeiCalendar, TeiXmlWriterConfig}
import org.podval.tools.publish.site.{Hostname, HttpUrl, Site, SiteCredit}
import org.podval.xml.{Xml, XmlAttribute, XmlDocument, XmlName}

/** Fills `publicationStmt`, `sourceDesc`, `langUsage`, `calendarDesc`, and `revisionDesc`
  * on a re-read of the source TEI. Does not rewrite the git file.
  */
object TeiStamp:
  def render(page: FullMarkupPage): String =
    page.source.get.readRaw() match
      case MarkupRead.Parsed(_, raw) =>
        TeiXmlWriterConfig.render(XmlDocument.xml(stamp(page, raw)))
      case MarkupRead.Malformed(_, _) =>
        ""

  private def stamp(page: FullMarkupPage, raw: Xml.Element): Xml.Element =
    val (pre, rest) = raw.getChildren.span(node => !node.asElement.exists(_.isNamed("teiHeader")))
    rest match
      case head +: tail =>
        val header: Xml.Element = head.asElement.getOrElse(elem(raw, "teiHeader"))
        raw.setChildren(pre ++ Seq(stampedHeader(header, raw, page)) ++ tail)
      case Seq() =>
        raw.setChildren(pre ++ Seq(stampedHeader(elem(raw, "teiHeader"), raw, page)))

  private def stampedHeader(header: Xml.Element, root: Xml.Element, page: FullMarkupPage): Xml.Element =
    val lang: Option[LanguageCode] = DocumentHeader.harvest(root).flatMap(_.lang)
    val profile: Option[Xml.Element] = stampedProfile(header, root, page, lang)
    val rest: Seq[Xml.Node] = without(header, Set("fileDesc", "profileDesc", "revisionDesc"))
    header.setChildren(
      Seq(stampedFileDesc(header, root, page)) ++
        rest ++
        profile.toSeq ++
        Seq(revisionDesc(root, page))
    )

  private def stampedFileDesc(header: Xml.Element, root: Xml.Element, page: FullMarkupPage): Xml.Element =
    val existing: Xml.Element = child(header, "fileDesc").getOrElse(elem(root, "fileDesc"))
    val kept: Seq[Xml.Node] = without(existing, Set("publicationStmt", "sourceDesc"))
    val stamped: Seq[Xml.Node] =
      Seq(publicationStmt(root, page)) ++ sourceDesc(root, page).toSeq
    existing.setChildren(insertAfter(kept, "titleStmt", stamped))

  private def stampedProfile(
    header: Xml.Element,
    root: Xml.Element,
    page: FullMarkupPage,
    lang: Option[LanguageCode]
  ): Option[Xml.Element] =
    val additions: Seq[Xml.Element] =
      langUsage(root, lang).toSeq ++ calendarDesc(root, page.site.config.teiDefaultCalendar).toSeq
    child(header, "profileDesc") match
      case Some(existing) =>
        Some(existing.setChildren(without(existing, Set("langUsage", "calendarDesc")) ++ additions))
      case None if additions.nonEmpty =>
        Some(elem(root, "profileDesc", additions))
      case None =>
        None

  private def publicationStmt(root: Xml.Element, page: FullMarkupPage): Xml.Element =
    val credit: SiteCredit = page.site.credit
    val edition: Option[Xml.Element] =
      credit.title.map: text =>
        elem(root, "name", Seq(Xml.text(text)))
    val publisher: Xml.Element = elem(root, "publisher", edition.toSeq ++ Seq(
      elem(root, "ptr").set("target", page.site.https("/"))
    ))
    val authority: Option[Xml.Element] =
      credit.attributionName.map(name => authorityOf(root, name, credit.attributionDomain))
    val availability: Option[Xml.Element] =
      credit.licenseName.map(name => availabilityOf(root, name, credit.licenseLink))
    val date: Option[Xml.Element] = page.site.git.head.map: head =>
      elem(root, "date").set("when", page.site.publishedWhen(head.time))
    elem(root, "publicationStmt", Seq(publisher) ++ authority.toSeq ++ availability.toSeq ++ date.toSeq)

  private def authorityOf(root: Xml.Element, name: String, domain: Option[Hostname]): Xml.Element =
    val nameEl: Xml.Element = elem(root, "name", Seq(Xml.text(name)))
    val link: Option[Xml.Element] =
      domain.map(host => elem(root, "ptr").set("target", Site.https(host, "/")))
    elem(root, "authority", Seq(nameEl) ++ link.toSeq)

  private def availabilityOf(root: Xml.Element, name: String, link: Option[HttpUrl]): Xml.Element =
    val base: Xml.Element = elem(root, "licence", Seq(Xml.text(name)))
    val licence: Xml.Element = link.fold(base)(target => base.set("target", target.written))
    elem(root, "availability", Seq(licence)).set("status", "free")

  private def sourceDesc(root: Xml.Element, page: FullMarkupPage): Option[Xml.Element] =
    val path: Option[Xml.Element] =
      Option(ArchivePath.addressLabel(page)).filter(_.nonEmpty).map(para(root, _))
    val facsimiles: Option[Xml.Element] =
      page.site.config.facsimilesUrl.map(url => para(root, url.written))
    val paras: Seq[Xml.Element] = path.toSeq ++ facsimiles.toSeq
    Option.when(paras.nonEmpty)(elem(root, "sourceDesc", paras))

  private def langUsage(root: Xml.Element, lang: Option[LanguageCode]): Option[Xml.Element] =
    lang.map: code =>
      elem(root, "langUsage", Seq(
        elem(root, "language", Seq(Xml.text(code.authored))).set("ident", code.authored)
      ))

  private def calendarDesc(root: Xml.Element, calendar: Option[TeiCalendar]): Option[Xml.Element] =
    calendar.map: cal =>
      val calendarEl: Xml.Element =
        elem(root, "calendar", Seq(para(root, cal.prose))).set(XmlAttribute.XmlId, cal.xmlId)
      elem(root, "calendarDesc", Seq(calendarEl))

  private def revisionDesc(root: Xml.Element, page: FullMarkupPage): Xml.Element =
    val sha: Option[String] = page.site.git.head.map(_.sha)
    val when: Option[String] = page.site.git.head.map(head => page.site.publishedWhen(head.time))
    val ptr: Option[Xml.Element] =
      page.sourcePath.map(_.toString).flatMap(page.site.git.commitBlobUrl).map: url =>
        elem(root, "ptr").set("target", url)
    val base: Xml.Element = elem(root, "change", Seq(para(root, revisionSentence(sha))) ++ ptr.toSeq)
    val change: Xml.Element = when.fold(base)(value => base.set("when", value))
    elem(root, "revisionDesc", Seq(change))

  private def revisionSentence(sha: Option[String]): String =
    val sentence: String = "This published file is generated. The file in git is the source."
    sha.fold(sentence)(id => s"This published file is generated. The file in git is the source ($id).")

  /** New elements carry the root namespace so the writer does not clear a default `xmlns`. */
  private def elem(root: Xml.Element, local: String, children: Seq[Xml.Node] = Seq.empty): Xml.Element =
    Xml.element(XmlName(local, root.getName.namespace), Seq.empty, children)

  private def para(root: Xml.Element, text: String): Xml.Element =
    elem(root, "p", Seq(Xml.text(text)))

  private def child(element: Xml.Element, name: String): Option[Xml.Element] =
    element.childElements.find(_.isNamed(name))

  private def without(element: Xml.Element, names: Set[String]): Seq[Xml.Node] =
    element.getChildren.filterNot(node => node.asElement.exists(el => names.contains(el.getName.localName)))

  private def insertAfter(children: Seq[Xml.Node], afterLocal: String, insert: Seq[Xml.Node]): Seq[Xml.Node] =
    val (pre, rest) = children.span(node => !node.asElement.exists(_.isNamed(afterLocal)))
    rest match
      case head +: tail => pre ++ Seq(head) ++ insert ++ tail
      case Seq() => pre ++ insert
