package org.podval.tools.publish.page

import org.podval.tools.publish.markup.{EntityKind, EntityList, EntityListSpec}
import org.podval.tools.publish.site.{PageError, Path}
import org.podval.xml.{Xml, XmlElement}
import java.text.Collator
import java.util.Locale

/** Member lists for a TEI `entityLists` catalog, generated at render so the harvested
  * XML `Site.load` walks has no member hrefs (no backlinks). */
object EntityLists:
  /** URL prefix for list subpages and the Worker identity alias.
    * Directory catalog (`name/index.html`) → `name`; leaf (`lists.html`) → `lists`. */
  def prefix(catalog: Page): Seq[String] =
    if catalog.isDirectory then catalog.path.path.init
    else catalog.path.withoutHtml.path

  def listPath(catalog: Page, spec: EntityList): Path =
    Path(prefix(catalog) :+ spec.id).html

  def members(spec: EntityList, pages: Seq[Page]): Seq[Page] =
    val matching: Seq[Page] =
      pages.filter(page => page.entityKind.contains(spec.kind) && page.entityRole == spec.role)
    if matching.isEmpty then matching
    else matching.sorted(using memberOrdering(matching.head))

  /** Heading order in the site language. The same heading keeps file-id order. */
  private def memberOrdering(sample: Page): Ordering[Page] =
    val collator: Collator = Collator.getInstance(localeOf(sample))
    collator.setStrength(Collator.TERTIARY)
    new Ordering[Page]:
      def compare(a: Page, b: Page): Int =
        val byName: Int = collator.compare(displayName(a), displayName(b))
        if byName != 0 then byName else fileId(a).compareTo(fileId(b))

  private def localeOf(page: Page): Locale =
    page.site.config.lang
      .map(_.trim)
      .filter(_.nonEmpty)
      .fold(Locale.ROOT)(lang => Locale.forLanguageTag(lang.replace('_', '-')))

  private[page] def fileId(page: Page): String =
    page.sourcePath.map(_.fileName).getOrElse(page.path.fileName)

  def kept(index: EntityListSpec.Index, pages: Seq[Page]): Seq[(EntityList, Seq[Page])] =
    index.lists.flatMap: spec =>
      val mem: Seq[Page] = members(spec, pages)
      Option.when(mem.nonEmpty)(spec -> mem)

  /** Overall catalog: one non-empty list is that list; two or more is TOC only. */
  def generate(page: Page, index: EntityListSpec.Index): Xml.Element =
    val keptLists: Seq[(EntityList, Seq[Page])] = kept(index, page.site.pages.pages)
    val body: Xml.Element = keptLists match
      case Seq((spec, mem)) =>
        listXml(spec, mem)
      case _ =>
        val children: Xml.Nodes =
          if keptLists.isEmpty then Seq.empty
          else Seq(tocXml(keptLists.map(_._1), page))
        Xml.element("entityLists").setChildren(children)
    withMentionsNav(page, body)

  /** After the inlined list or the TOC. Absent when this page advertises no file and no note. */
  def withMentionsNav(page: Page, body: Xml.Element): Xml.Element =
    MentionsJson.bodyNav(page).fold(body): nav =>
      Xml.element(XmlElement.Div).setChildren(Seq(body, nav))

  def listPages(
    catalog: Page,
    index: EntityListSpec.Index,
    existing: Path => Option[Page]
  ): List[EntityListPage] =
    val keptLists: Seq[(EntityList, Seq[Page])] = kept(index, catalog.site.pages.pages)
    if keptLists.length <= 1 then Nil
    else
      keptLists.toList.flatMap: (spec, mem) =>
        val path: Path = listPath(catalog, spec)
        existing(path) match
          case Some(markup: MarkupPage) if markup.doc.exists(_.asMarkup.isDefined) =>
            Some(EntityListPage(catalog.site, path, spec, mem, catalog))
          case Some(existingPage) =>
            catalog.site.error(
              path,
              PageError.Duplicate,
              s"entity list '${spec.id}' collides with $existingPage"
            )
            None
          case None =>
            Some(EntityListPage(catalog.site, path, spec, mem, catalog))

  def listXml(spec: EntityList, members: Seq[Page]): Xml.Element =
    val lines: Xml.Nodes = members.map(member =>
      Xml.element("l").setChildren(Seq(memberLink(member, spec.kind)))
    )
    Xml.element(spec.kind.listElement).setId(spec.id).setChildren(lines)

  def displayName(page: Page): String =
    page.entityDisplayName.getOrElse(page.title)

  private def tocXml(specs: Seq[EntityList], catalog: Page): Xml.Element =
    val items: Xml.Nodes = specs.map: spec =>
      Xml.element(XmlElement.Li).setChildren(Seq(
        NamedWindows.setXmlTarget(
          Xml.element(XmlElement.A).setHref(listPath(catalog, spec).toString).setText(spec.title),
          catalog
        )
      ))
    Xml.element(XmlElement.Ul).addClass("entity-lists-toc").setChildren(items)

  private def memberLink(page: Page, kind: EntityKind): Xml.Element =
    NamedWindows.setXmlTarget(
      Xml
        .element(XmlElement.A)
        .addClass("page-ref")
        .addClass(kind.nameElement)
        .setHref(page.real.publishedPath.toString)
        .setText(displayName(page)),
      page
    )
