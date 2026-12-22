package org.podval.tools.publish.markup

import de.undercouch.citeproc.CSL
import de.undercouch.citeproc.bibtex.{BibTeXConverter, BibTeXItemDataProvider}
import de.undercouch.citeproc.csl.{CSLCitation, CSLCitationItem, CSLCitationItemBuilder}
import org.podval.xml.{Xml, XmlElement, XmlParser}
import org.slf4j.{Logger, LoggerFactory}
import scala.jdk.CollectionConverters.CollectionHasAsScala
import java.io.{File, FileInputStream}

final class Bibliography(
  private val provider: Option[BibTeXItemDataProvider],
  val style: String,
  val lang: String,
  private val localeContext: String = ""
):
  private var localeWarned: Boolean = false
  def contains(key: String): Boolean =
    provider.exists(_.getIds.contains(key))

  def format(
    stubs: Seq[Xml.Element],
    errorReporter: PageErrorReporter = PageErrorReporter.Silent
  ): (Map[Xml.Element, Xml.Element], Option[Xml.Element]) =
    provider match
      case None =>
        (stubs.map(stub => stub -> Bibliography.unresolved(stub)).toMap, None)
      case Some(provider) =>
        val csl: CSL = citeproc(provider)
        csl.setOutputFormat("html")
        val replacements: Array[Xml.Element] = Array.ofDim(stubs.length)
        // getIndex counts makeCitation calls. A missing key or an unknown mode is not a call.
        val callStub: Array[Int] = Array.ofDim(stubs.length)
        var calls: Int = 0
        stubs.zipWithIndex.foreach: (stub, stubIndex) =>
          val items: Seq[Citation.Item] = Citation.itemsOf(stub)
          val missing: Seq[String] = items.map(_.key).filterNot(contains)
          Citation.modeOf(stub) match
            case Right(mode) if missing.isEmpty && items.nonEmpty =>
              val cslItems: Array[CSLCitationItem] = items.map(item =>
                var builder: CSLCitationItemBuilder = CSLCitationItemBuilder(item.key)
                item.locator.foreach(loc => builder = builder.locator(loc))
                mode match
                  case Citation.Mode.Narrative => builder = builder.authorOnly(true)
                  case Citation.Mode.SuppressAuthor => builder = builder.suppressAuthor(true)
                  case Citation.Mode.Parenthetical => ()
                builder.build()
              ).toArray
              val callOrdinal: Int = calls
              callStub(callOrdinal) = stubIndex
              calls += 1
              val citations = csl.makeCitation(CSLCitation(cslItems*)).asScala.toSeq
              if citations.isEmpty then
                throw IllegalStateException(
                  s"citeproc citation index $callOrdinal outside 0 until ${stubs.length}"
                )
              // Earlier entries are re-renders of previous calls. The last entry is the
              // citation just rendered: citeproc's index for it is generatedCitations.size()
              // after dropping an unchanged re-render, so it can collide with an earlier call.
              citations.dropRight(1).foreach: citation =>
                val index: Int = citation.getIndex
                if index < 0 || index >= stubs.length || index >= callOrdinal then
                  throw IllegalStateException(
                    s"citeproc citation index $index outside 0 until ${stubs.length}"
                  )
                val target: Int = callStub(index)
                replacements(target) = Bibliography.wrapCite(
                  citation.getText,
                  Citation.itemsOf(stubs(target)).map(_.key),
                  errorReporter
                )
              replacements(stubIndex) = Bibliography.wrapCite(
                citations.last.getText,
                items.map(_.key),
                errorReporter
              )
            case _ =>
              replacements(stubIndex) = Bibliography.unresolved(stub)
        val formattedList: Option[Xml.Element] =
          Option.when(stubs.exists(stub =>
            Citation.modeOf(stub).isRight && Citation.itemsOf(stub).exists(item => contains(item.key))
          )):
            val ids: Seq[String] = csl.getRegisteredItems.asScala.toSeq.map(_.getId).filter(_ != null)
            Bibliography.wrapList(csl.makeBibliography(), ids, errorReporter)
        (stubs.zipWithIndex.map((stub, index) => stub -> replacements(index)).toMap, formattedList)

  private def unknownLabels(stubs: Seq[Xml.Element]): Seq[String] =
    stubs.flatMap: stub =>
      val items: Seq[Citation.Item] = Citation.itemsOf(stub)
      val missing: Seq[String] = items.map(_.key).filterNot(contains)
      val keys: Option[String] =
        Option.when(missing.nonEmpty || items.isEmpty)(
          if missing.nonEmpty then missing.mkString(", ") else ""
        )
      val mode: Option[String] = Citation.modeOf(stub) match
        case Left(token) => Some(token)
        case Right(_) => None
      keys.toList ++ mode.toList

  def resolve(
    xml: Xml.Element,
    errorReporter: PageErrorReporter = PageErrorReporter.Silent
  ): (Xml.Element, Seq[String]) =
    val stubs: Seq[Xml.Element] = Citation.gather(xml)
    if stubs.isEmpty then (xml, Seq.empty)
    else
      val (replacements: Map[Xml.Element, Xml.Element], list: Option[Xml.Element]) =
        format(stubs, errorReporter)
      var replacedList: Boolean = false
      var result: Xml.Element = xml.transform(element =>
        if Citation.isCite(element) then replacements.getOrElse(element, element)
        else if Citation.isPlaceholder(element) then
          replacedList = true
          list.getOrElse(element)
        else element
      )
      list.filter(_ => !replacedList).foreach: bibliography =>
        result = result.setChildren(result.getChildren :+ bibliography)
      (result, unknownLabels(stubs))

  private def citeproc(provider: BibTeXItemDataProvider): CSL =
    try CSL(provider, style, lang)
    catch case e: IllegalArgumentException =>
      if !localeWarned then
        localeWarned = true
        val where: String = if localeContext.isEmpty then "" else s"$localeContext: "
        Bibliography.logger.warn(s"${where}no citeproc locale for '$lang'; using en-US (${e.getMessage})")
      CSL(provider, style, "en-US")

object Bibliography:
  private val logger: Logger = LoggerFactory.getLogger(classOf[Bibliography])

  def load(
    documentDirectory: File,
    bibliography: Option[String],
    csl: Option[String],
    lang: Option[String],
    localeContext: String = ""
  ): Bibliography =
    val locale: String = lang.getOrElse("en-US")
    (bibliography, csl) match
      case (Some(name), Some(style)) =>
        val file = File(documentDirectory, name)
        if !file.isFile then Bibliography(None, style, locale, localeContext)
        else
          val provider: BibTeXItemDataProvider = BibTeXItemDataProvider()
          val in: FileInputStream = FileInputStream(file)
          try provider.addDatabase(BibTeXConverter().loadDatabase(in))
          finally in.close()
          Bibliography(Some(provider), style, locale, localeContext)
      case _ => Bibliography(None, csl.getOrElse(""), locale, localeContext)

  private def unresolved(stub: Xml.Element): Xml.Element =
    val keys: String = Citation.itemsOf(stub).map(_.key).mkString("; ")
    stub.add(Citation.UnresolvedClass).setText(if keys.nonEmpty then keys else "?")

  private[markup] def wrapCite(
    html: String,
    keys: Seq[String],
    errorReporter: PageErrorReporter
  ): Xml.Element =
    val cite: Xml.Element = Xml
      .element(XmlElement.A)
      .add(Citation.CiteClass)
      .setChildren(parseFragment(html, errorReporter))
    keys.headOption.fold(cite)(key => cite.setHref(Citation.entryHref(key)))

  private def wrapList(
    bibl: de.undercouch.citeproc.output.Bibliography,
    ids: Seq[String],
    errorReporter: PageErrorReporter
  ): Xml.Element =
    val entries: String = Option(bibl.getEntries).toSeq.flatten.mkString
    val html: String =
      Option(bibl.getBibStart).getOrElse("""<div class="csl-bib-body">""") +
        entries +
        Option(bibl.getBibEnd).getOrElse("</div>")
    Citation.listPlaceholder.setChildren(assignEntryIds(parseFragment(html, errorReporter), ids))

  private def assignEntryIds(nodes: Xml.Nodes, ids: Seq[String]): Xml.Nodes =
    var i: Int = 0
    def walk(nodes: Xml.Nodes): Xml.Nodes = nodes.map: node =>
      node.asElement match
        case Some(element) if element.hasClass("csl-entry") && i < ids.length =>
          val keyed: Xml.Element = element.setId(Citation.entryId(ids(i)))
          i += 1
          keyed
        case Some(element) => element.setChildren(walk(element.getChildren))
        case None => node
    walk(nodes)

  private[markup] def parseFragment(
    html: String,
    errorReporter: PageErrorReporter
  ): Xml.Nodes =
    XmlParser.parseHtmlFragment(html) match
      case Right(nodes) => nodes
      case Left(error) =>
        errorReporter.error(
          PageErrorKind.MalformedXml,
          "malformed bibliography HTML",
          Some(error)
        )
        Seq.empty
