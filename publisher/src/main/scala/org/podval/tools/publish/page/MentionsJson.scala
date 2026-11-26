package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.markup.{EntityKind, EntityList, LinkKind, Pb}
import org.podval.tools.publish.site.{Messages, PageError, Path, Seo, Site}
import org.podval.tools.publish.util.{Git, Json}
import org.podval.xml.{Xml, XmlAttribute}
import org.podval.xml.dsl.{*, given}
import java.nio.charset.StandardCharsets
import scala.collection.mutable

/** One file per non-empty person list. Place and org lists are not files. */
final class MentionsJson(
  site: Site,
  path: Path,
  private val catalog: Page,
  spec: EntityList,
  private val members: Seq[Page]
) extends SyntheticAsset(site, path):
  require(spec.kind == EntityKind.Person, spec.id)

  override def textContent: String = MentionsJson.emit(this)

object MentionsJson:
  /** Shared by every file of one site. `Pages` holds it so the walk runs once. */
  private[publish] final class Harvest(
    val mentions: Seq[Mention],
    val noteByCatalog: Map[Page, Page]
  )

  private[publish] final class Mention(
    val person: Page,
    val document: Page,
    val n: Option[String],
    val form: String
  )

  private[publish] def harvest(site: Site): Harvest =
    val mentions: Seq[Mention] = dropRepeatedTranslations(site.pages.pages.flatMap(mentionsIn))
    val notes: Seq[(Page, Page)] = site.pages.pages.flatMap: page =>
      page.doc.flatMap(_.asEntityLists).flatMap(lists => resolveNote(page, lists.index.describedBy))
    new Harvest(mentions, notes.toMap)

  private[page] def headLinks(page: Page): Seq[Xml.Element] =
    val files: Seq[Xml.Element] = filesOf(page).map: (spec, jsonPath) =>
      link(
        rel := "alternate",
        `type` := "application/json",
        titleAttr := spec.title,
        href := s"${page.site.uri}$jsonPath"
      )
    val note: Seq[Xml.Element] = noteOf(page).toSeq.map: target =>
      link(rel := "describedby", href := Seo.canonical(target))
    files ++ note

  private[page] def bodyNav(page: Page): Option[Xml.Element] =
    val files: Seq[(EntityList, Path)] = filesOf(page)
    val note: Option[Page] = noteOf(page)
    if files.isEmpty && note.isEmpty then None
    else
      given Language.Spec = page.site.languageSpec
      val fileLinks: Seq[Xml.Element] = files.map: (spec, jsonPath) =>
        a(href := jsonPath.toString, Messages.text("mentions.file", "list" -> spec.title))
      val noteLink: Option[Xml.Element] = note.map: target =>
        a(href := target.publishedPath.toString, Messages.text("mentions.note"))
      Some(nav(className := "mentions-files", fileLinks ++ noteLink.toSeq))

  private def emit(file: MentionsJson): String =
    val harvest: Harvest = file.site.pages.mentions
    val describedBy: Option[String] = harvest.noteByCatalog.get(file.catalog).map(Seo.canonical)
    val persons: String = file.members.map: member =>
      s"${Json.string(EntityLists.fileId(member))}:${personJson(member, harvest.mentions)}"
    .mkString("{", ",", "}")
    val head: Option[Git.Head] = file.site.git.head
    val fields: Seq[(String, String)] = Seq(
      Some("format" -> "1"),
      head.map(commit => "commit" -> Json.string(commit.sha)),
      head.map(commit => "date" -> Json.string(file.site.publishedWhen(commit.time))),
      Some("url" -> Json.string(Seo.canonical(file))),
      describedBy.map(value => "describedBy" -> Json.string(value)),
      Some("persons" -> persons)
    ).flatten
    val json: String = obj(fields)
    val bytes: Int = json.getBytes(StandardCharsets.UTF_8).length
    file.site.log.info(s"mentions: ${file.members.size} persons, $bytes bytes → ${file.path}")
    json

  private def personJson(person: Page, mentions: Seq[Mention]): String =
    val cases: Seq[String] = caseObjects(person, mentions.filter(_.person == person.real))
    obj(Seq(
      "name" -> Json.string(EntityLists.displayName(person)),
      "url" -> Json.string(Seo.canonical(person.real)),
      "cases" -> arr(cases)
    ))

  private def caseObjects(person: Page, mentions: Seq[Mention]): Seq[String] =
    val collections: Seq[Page] = mentions.flatMap(m => StoreIndexes.collectionOf(m.document)).distinct
    val caseLess: Seq[Page] = mentions
      .filter(m => StoreIndexes.collectionOf(m.document).isEmpty)
      .map(_.document)
      .distinct
      .sortBy(_.publishedPath.toString)
    orderCollections(person.site, collections).map(collectionJson(_, mentions)) ++
      caseLess.map(document => pagesOnly(document, mentions))

  /** One root keeps that root's tree order. Any other count is the published path. */
  private def orderCollections(site: Site, collections: Seq[Page]): Seq[Page] =
    site.pages.pages.filter(StoreIndexes.isRootStore) match
      case Seq(root) =>
        val under: Seq[Page] = StoreIndexes.collectionsUnder(root).filter(collections.contains)
        val rest: Seq[Page] = collections.filterNot(under.contains).sortBy(_.publishedPath.toString)
        under ++ rest
      case _ =>
        collections.sortBy(_.publishedPath.toString)

  private def collectionJson(collection: Page, mentions: Seq[Mention]): String =
    val mine: Seq[Mention] = mentions.filter(m => StoreIndexes.collectionOf(m.document).contains(collection))
    obj(Seq(
      "address" -> Json.string(PageHeader.collectionAddress(collection)),
      "selectors" -> selectorsOf(collection),
      "url" -> Json.string(Seo.canonical(collection)),
      "pages" -> arr(pagesOf(collection, mine))
    ))

  private def pagesOnly(document: Page, mentions: Seq[Mention]): String =
    obj(Seq("pages" -> arr(pageObjects(document, mentions.filter(_.document == document)))))

  private def pagesOf(collection: Page, mentions: Seq[Mention]): Seq[String] =
    val docs: Seq[Page] = mentions.map(_.document).distinct
    documentsIn(collection, docs).flatMap: document =>
      pageObjects(document, mentions.filter(_.document == document))

  private def documentsIn(collection: Page, docs: Seq[Page]): Seq[Page] =
    val originals: Seq[Page] = collection match
      case directory: DirectoryPage =>
        CollectionIndex.originalsUnder(directory).filter(docs.contains)
      case _ =>
        docs.filterNot(CollectionIndex.isTranslation).sortBy(CollectionIndex.baseName)
    val translations: Seq[Page] =
      docs.filter(CollectionIndex.isTranslation).sortBy(CollectionIndex.baseName)
    val used: Set[Page] = (originals ++ translations).toSet
    val leftover: Seq[Page] = docs.filterNot(used.contains).sortBy(_.publishedPath.toString)
    originals ++ translations ++ leftover

  private def pageObjects(document: Page, mentions: Seq[Mention]): Seq[String] =
    val year: Option[String] = yearOf(document)
    val grouped: Vector[(Option[String], Vector[String])] =
      mentions.foldLeft(Vector.empty[(Option[String], Vector[String])]): (acc, mention) =>
        acc.lastOption match
          case Some((n, forms)) if n == mention.n =>
            val next: Vector[String] = if forms.contains(mention.form) then forms else forms :+ mention.form
            acc.init :+ ((n, next))
          case _ =>
            acc :+ ((mention.n, Vector(mention.form)))
    grouped.map: (n, forms) =>
      obj(List(
        n.map(value => "n" -> Json.string(value)),
        Some("forms" -> arr(forms.map(Json.string))),
        Some("url" -> Json.string(pageUrl(document, n))),
        year.map(value => "year" -> Json.string(value))
      ).flatten)

  /** The token `citationDate` stores. Absent `@when` omits the key on every entry of this document. */
  private def yearOf(document: Page): Option[String] =
    document.doc.flatMap(_.documentHeader).flatMap(_.date).flatMap(_.get("when")).map(_.trim).filter(_.nonEmpty)

  private def pageUrl(document: Page, n: Option[String]): String =
    val canonical: String = Seo.canonical(document)
    n.fold(canonical)(value => s"$canonical#${Pb.pageId(value)}")

  private def selectorsOf(collection: Page): String =
    val parts: Seq[String] = (PageHeader.visibleAncestors(collection) :+ collection).flatMap: page =>
      val name: String = PageHeader.pageDisplayName(page).trim
      PageHeader.selectorName(page).filter(_ => name.nonEmpty).map: selector =>
        obj(Seq("selector" -> Json.string(selector), "name" -> Json.string(name)))
    arr(parts)

  private def obj(fields: Seq[(String, String)]): String =
    fields.map((key, value) => s""""$key":$value""").mkString("{", ",", "}")

  private def arr(values: Seq[String]): String =
    values.mkString("[", ",", "]")

  private def filesOf(page: Page): Seq[(EntityList, Path)] = page match
    case list: EntityListPage if list.spec.kind == EntityKind.Person =>
      Seq(list.spec -> jsonPath(list.catalog, list.spec))
    case _ if page.doc.exists(_.asEntityLists.isDefined) =>
      val index = page.doc.flatMap(_.asEntityLists).get.index
      EntityLists.kept(index, page.site.pages.pages).collect:
        case (spec, _) if spec.kind == EntityKind.Person =>
          spec -> jsonPath(page, spec)
    case _ =>
      Seq.empty

  /** A place or org list page is not a catalog, and it does not advertise the note. */
  private def noteOf(page: Page): Option[Page] =
    catalogForNote(page).flatMap(catalog => page.site.pages.mentions.noteByCatalog.get(catalog))

  private def catalogForNote(page: Page): Option[Page] = page match
    case list: EntityListPage if list.spec.kind == EntityKind.Person => Some(list.catalog)
    case _ if page.doc.exists(_.asEntityLists.isDefined) => Some(page)
    case _ => None

  private def jsonPath(catalog: Page, spec: EntityList): Path =
    EntityLists.listPath(catalog, spec).withExtension("json")

  private def mentionsIn(page: Page): Seq[Mention] =
    if CollectionIndex.isReading(page) || !page.doc.exists(_.publishesTei) then Seq.empty
    else page.source.toSeq.flatMap: source =>
      val found: mutable.ListBuffer[Mention] = mutable.ListBuffer.empty
      val seen: mutable.Set[(Page, Option[String], String)] = mutable.Set.empty
      def walk(element: Xml.Element, n: Option[String], ancestors: List[Xml.Element]): Option[String] =
        // A `pb` without `@n` does not open a page. `missing` and `empty` still do when `@n` is set.
        val opened: Option[String] =
          if element.isNamed("pb") then element.get("n").map(_.trim).filter(_.nonEmpty).orElse(n)
          else n
        record(page, element, n, ancestors, seen, found)
        element.childElements.foldLeft(opened): (current, child) =>
          walk(child, current, element :: ancestors)
      val _ = walk(source.readRaw(), None, Nil)
      found.toSeq

  private def record(
    document: Page,
    element: Xml.Element,
    n: Option[String],
    ancestors: List[Xml.Element],
    seen: mutable.Set[(Page, Option[String], String)],
    found: mutable.ListBuffer[Mention]
  ): Unit =
    if element.isNamed("persName") && !credited(ancestors) then
      val form: String = element.getText.replaceAll("\\s+", " ").trim
      element.get("ref").map(_.trim).filter(_.nonEmpty).filter(_ => form.nonEmpty).foreach: ref =>
        // `kind = None` title-walks and can bind a note with this stem.
        document.site.pages.resolve(ref, Some(LinkKind.Entity(EntityKind.Person)), document).foreach: link =>
          val person: Page = link.page.real
          if person.entityKind.contains(EntityKind.Person) then
            val key: (Page, Option[String], String) = (person, n, form)
            if !seen.contains(key) then
              seen += key
              found += new Mention(person, document, n, form)

  /** Whole `@role`, same as `DocumentHeader.editors`. A two-word role is not a transcriber. */
  private def credited(ancestors: List[Xml.Element]): Boolean =
    ancestors.exists: el =>
      el.isNamed("editor") && (
        el.get(XmlAttribute.Role).contains("transcriber") ||
        el.get(XmlAttribute.Role).contains("translator")
      )

  /** The original already has this person on this key, including the pre-`pb` bucket. Forms stay put. */
  private def dropRepeatedTranslations(mentions: Seq[Mention]): Seq[Mention] =
    val keys: Set[(Page, Page, Option[String])] =
      mentions.map(mention => (mention.person, mention.document, mention.n)).toSet
    mentions.filter: mention =>
      originalOf(mention.document).forall(original => !keys.contains((mention.person, original, mention.n)))

  private def originalOf(page: Page): Option[Page] =
    if !CollectionIndex.isTranslation(page) then None
    else page.site.pages.alternates.cluster(page).map(_.original.page)

  private def resolveNote(catalog: Page, ptr: Option[Xml.Element]): Option[(Page, Page)] =
    ptr.flatMap: element =>
      val target: String = element.get("target").getOrElse("").trim
      val resolved: Option[Page] =
        Option.when(target.nonEmpty)(target).flatMap: ref =>
          catalog.site.pages.resolve(ref, None, catalog).map(_.page.real)
      resolved match
        case Some(note) => Some(catalog -> note)
        case None =>
          catalog.site.error(
            catalog.sourcePath.getOrElse(catalog.path),
            PageError.Unresolved,
            s"unresolved mentions note '$target'"
          )
          None
