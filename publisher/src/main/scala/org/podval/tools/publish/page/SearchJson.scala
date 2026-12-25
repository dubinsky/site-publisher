package org.podval.tools.publish.page

import org.podval.tools.publish.markup.{PlainText, SearchQuery, TaskQuery, TeiDate}
import org.podval.tools.publish.path.{Path, UrlPath}
import org.podval.tools.publish.site.{CollectionAliases, Site}
import org.podval.tools.publish.util.{Icon, Json}
import org.podval.xml.Xml
import java.nio.charset.StandardCharsets

final class SearchJson(site: Site) extends SyntheticAsset(site, SearchJson.path):
  override protected def iconDefault: Icon = Icon("magnifying-glass", Icon.Solid)

  override def textContent: String = SearchJson.emit(site)

object SearchJson:
  val path: Path = Path("search").withExtension("json")
  val version: Int = 2
  private val warnCharacters: Int = 8000000

  private[publish] final case class TaskBit(text: String, done: Boolean)

  private[publish] final class Record(
    val href: Path,
    val title: String,
    val kind: SearchKind,
    val date: String,
    val years: Seq[Int],
    val archive: String,
    val archiveLabel: String,
    val path: String,
    val lang: String,
    val text: String,
    val fileName: String,
    val source: Option[Path],
    val tags: Seq[String],
    val tasks: Seq[TaskBit],
    val target: Option[String]
  )

  def collect(site: Site, tasks: Seq[TaskQuery.Listed]): Seq[Record] =
    site.pages.pages.flatMap(page => asRecord(page, tasks)).sortBy(_.href.toString)

  def hit(record: Record): SearchQuery.Hit =
    SearchQuery.Hit(
      tokens = SearchQuery.tokens(record.text),
      tags = record.tags,
      fileName = record.fileName,
      sourcePath = record.source.map(_.toString).getOrElse(""),
      tasks = record.tasks.map(task => SearchQuery.TaskText(SearchQuery.tokens(task.text), task.done))
    )

  def publicHref(site: Site, record: Record): String =
    CollectionAliases.canonicalPath(record.href, site.pages.collectionAliasEntries).written

  def emit(site: Site): String =
    val records: Seq[Record] = site.queryBlock.records
    val characters: Int = records.map(_.text.length).sum
    val json: String =
      Json.obj(Seq("version" -> version.toString, "records" -> Json.arr(records.map(record => recordJson(site, record)))))
    val bytes: Int = json.getBytes(StandardCharsets.UTF_8).length
    site.log.info(s"search: ${records.size} records, $characters characters, $bytes bytes → $path")
    if characters > warnCharacters then
      site.log.warn(
        s"search text is $characters characters; exceeding $warnCharacters; the file is still written"
      )
    json

  private def asRecord(page: Page, tasks: Seq[TaskQuery.Listed]): Option[Record] =
    GraphOwner.included(page, page.site.config.search.excludePathPrefixes)
      .filterNot(_.isReading)
      .flatMap: owner =>
        val href: Path = owner.publishedPath
        recordOf(owner, tasks.filter(_.href == href))

  private def recordOf(page: FullMarkupPage, tasks: Seq[TaskQuery.Listed]): Option[Record] =
    kindOf(page) match
      case None => None
      case Some(kind) =>
        textOf(page, kind).map(text => build(page, kind, text, tasks))

  private def kindOf(page: FullMarkupPage): Option[SearchKind] =
    ContentKind.of(page) match
      case ContentKind.TeiDocument => Some(SearchKind.Document)
      case ContentKind.Entity => Some(SearchKind.Name)
      case ContentKind.Collection => Some(SearchKind.Collection)
      case ContentKind.Post | ContentKind.Directory | ContentKind.Note => Some(SearchKind.Note)
      case ContentKind.EntityLists | ContentKind.Store => None

  private def textOf(page: FullMarkupPage, kind: SearchKind): Option[String] =
    def authoredRaw: Option[Xml.Element] =
      page.source.flatMap: source =>
        source.readRaw() match
          case MarkupRead.Parsed(_, xml) => Some(xml)
          case MarkupRead.Malformed(_, _) => None
    kind match
      case SearchKind.Document => authoredRaw.map(PlainText.diplomaticBody)
      case SearchKind.Name => authoredRaw.map(xml => PlainText.visible(xml, skipNotes = false, skipTips = false))
      case SearchKind.Note => page.doc.map(doc => PlainText.visible(doc.xml, skipNotes = false, skipTips = true))
      case SearchKind.Collection => page.store.map(collectionText)

  private def collectionText(store: StoreContent): String =
    val title: String = store.title.fold("")(PlainText.visible(_, skipNotes = true, skipTips = false))
    val abstractText: String = store.description.fold("")(PlainText.visible(_, skipNotes = true, skipTips = false))
    if title.isEmpty then abstractText
    else if abstractText.isEmpty then title
    else s"$title\n$abstractText"

  private def build(
    page: FullMarkupPage,
    kind: SearchKind,
    text: String,
    tasks: Seq[TaskQuery.Listed]
  ): Record =
    val (date, years) = whenOf(page, kind)
    val (archive, archiveLabel) = archiveOf(page)
    Record(
      href = page.publishedPath,
      title = page.title,
      kind = kind,
      date = date,
      years = years,
      archive = archive,
      archiveLabel = archiveLabel,
      path = pathLabel(page),
      lang = langOf(page),
      text = text,
      fileName = fileLabel(page),
      source = page.sourcePath,
      tags = page.tags,
      tasks = tasks.map(task => TaskBit(task.text, task.done)),
      target = NamedWindows.targetAttr(page)
    )

  private def fileLabel(page: Page): String =
    page.sourcePath.map(source => source.fileName + source.extensionString).getOrElse(page.fileName)

  private def whenOf(page: FullMarkupPage, kind: SearchKind): (String, Seq[Int]) = kind match
    case SearchKind.Document =>
      val filing: TeiDate.Filing =
        page.doc.flatMap(_.documentHeader).fold(TeiDate.emptyFiling)(_.filedDate)
      (filing.label, filing.years)
    case SearchKind.Note =>
      page.date.map(_.localDate).fold(("", Seq.empty[Int])): local =>
        (local.toString, Seq(local.getYear))
    case SearchKind.Name | SearchKind.Collection =>
      ("", Seq.empty)

  private def langOf(page: FullMarkupPage): String =
    page.source.flatMap(_.fileLanguage).map(_.code).getOrElse("")

  private def archiveOf(page: Page): (String, String) =
    archivePage(page).fold(("", "")): storePage =>
      val id: String = storePage.sourcePath.map(_.fileName).getOrElse("")
      val label: String = storePage.names.doFind(storePage.site.languageSpec).name
      (id, label)

  private def pathLabel(page: Page): String =
    rootStore(page).fold(""): root =>
      StoreIndexes.documentPath(page, root)

  private def rootStore(page: Page): Option[Page] =
    (StoreTree.ancestors(page) :+ page).find(StoreIndexes.isRootStore)

  /** First store under the root. Same chain the year page uses for the archive id. */
  private def archivePage(page: Page): Option[Page] =
    rootStore(page).flatMap(root => StoreTree.archiveUnder(page, root))

  private def recordJson(site: Site, record: Record): String =
    val fields: Seq[(String, String)] = Seq(
      "href" -> Json.string(UrlPath.encodePath(publicHref(site, record))),
      "title" -> Json.string(record.title),
      "kind" -> Json.string(record.kind.token),
      "date" -> Json.string(record.date),
      "years" -> Json.arr(record.years.map(_.toString)),
      "archive" -> Json.string(record.archive),
      "archiveLabel" -> Json.string(record.archiveLabel),
      "path" -> Json.string(record.path),
      "lang" -> Json.string(record.lang),
      "text" -> Json.string(record.text),
      "file" -> Json.string(record.fileName),
      "source" -> Json.string(record.source.map(_.toString).getOrElse("")),
      "tags" -> Json.arr(record.tags.map(Json.string)),
      "tasks" -> Json.arr(record.tasks.map(taskJson))
    ) ++ record.target.toList.map(name => "target" -> Json.string(name))
    Json.obj(fields)

  private def taskJson(task: TaskBit): String =
    Json.obj(Seq(
      "text" -> Json.string(task.text),
      "done" -> (if task.done then "true" else "false")
    ))
