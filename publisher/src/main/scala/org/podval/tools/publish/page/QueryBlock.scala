package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.markup.{LanguageClass, Messages, PageErrorKind, PlainText, SearchQuery, TaskList,
  TaskQuery}
import org.podval.tools.publish.path.{Path, UrlPath}
import org.podval.tools.publish.site.Site
import org.podval.xml.{Xml, XmlElement}
import org.podval.xml.dsl.{*, given}

/** Markdown `query` and `tasks` fences, replaced when the page is rendered. */
final class QueryBlock(site: Site):
  private var tasksVar: Seq[TaskQuery.Listed] = Nil
  private var recordsVar: Seq[SearchJson.Record] = Nil

  def records: Seq[SearchJson.Record] = recordsVar

  def harvest(): Unit =
    tasksVar = harvestTasks()
    recordsVar = SearchJson.collect(site, tasksVar)

  def expand(xml: Xml.Element, content: PageContent, report: Boolean): Xml.Element =
    xml.transform: element =>
      fence(element, LanguageClass.tasks) match
        case Some(source) => expandTasks(element, source, content, report)
        case None =>
          fence(element, LanguageClass.query) match
            case Some(source) => expandQuery(element, source, content, report)
            case None => element

  private def expandTasks(
    keep: Xml.Element,
    source: String,
    content: PageContent,
    report: Boolean
  ): Xml.Element =
    TaskQuery.parse(source) match
      case Left(error) => reject(keep, content, report, error)
      case Right(instructions) =>
        val listed: Seq[TaskQuery.Listed] = TaskQuery.select(instructions, tasksVar)
        if listed.isEmpty then empty(content) else taskList(listed)

  private def expandQuery(
    keep: Xml.Element,
    source: String,
    content: PageContent,
    report: Boolean
  ): Xml.Element =
    if source.trim.isEmpty then empty(content)
    else SearchQuery.parse(source) match
      case Left(error) => reject(keep, content, report, error)
      case Right(parsed) =>
        val matched: Seq[SearchJson.Record] = recordsVar.filter: record =>
          SearchQuery.matches(parsed.node, SearchJson.hit(record))
        if matched.isEmpty then empty(content) else queryList(matched)

  private def reject(keep: Xml.Element, content: PageContent, report: Boolean, detail: String): Xml.Element =
    if report then content.source.error(PageErrorKind.UnknownQuery, detail)
    keep

  private def empty(content: PageContent): Xml.Element =
    given Language.Spec = content.source.languageSpec
    p(className := "query-empty", Messages.text("search.none"))

  private def taskList(listed: Seq[TaskQuery.Listed]): Xml.Element =
    val items: Seq[Xml.Element] = listed.map: task =>
      TaskList.asItem(Xml.element("li"), task.done, Seq(a(href := site.publicHref(Path.fromHref(task.href)), task.text)))
    TaskList.asList(Xml.element("ul").setChildren(items)).addClass("task-query")

  private def queryList(records: Seq[SearchJson.Record]): Xml.Element =
    ul(className := "query-results").setChildren:
      records.map(record => li(a(href := UrlPath.encodePath(record.href), record.title)))

  private def fence(element: Xml.Element, language: String): Option[String] =
    if !element.isElement(XmlElement.Pre) then None
    else
      val wanted: String = s"${LanguageClass.prefix}-$language"
      val code: Option[Xml.Element] = element.childElements.find(_.isElement(XmlElement.Code))
      val marked: Boolean = code.exists(hasLanguage(_, wanted)) || hasLanguage(element, wanted)
      if marked then code.map(_.getText).orElse(Some(element.getText)) else None

  private def hasLanguage(element: Xml.Element, wanted: String): Boolean =
    element.getClasses.exists(_.equalsIgnoreCase(wanted))

  private def harvestTasks(): Seq[TaskQuery.Listed] =
    site.pages.pages.flatMap: page =>
      GraphOwner.of(page).filter(_ eq page).toSeq.flatMap: owner =>
        val href: String = owner.publishedPath.toString
        AuthoredHarvest.linkContents(owner).flatMap: content =>
          content.xml.gather(element => Option.when(TaskList.isItem(element))(listed(element, href)))

  private def listed(li: Xml.Element, href: String): TaskQuery.Listed =
    val text: String = taskText(li)
    val done: Boolean = li.childElements.exists: element =>
      TaskList.isCheckbox(element) && element.get("checked").contains("checked")
    TaskQuery.Listed(text, done, TaskQuery.dueDate(text), TaskQuery.priority(text), href)

  private def taskText(li: Xml.Element): String =
    val kept: Xml.Nodes = li.getChildren.filterNot: node =>
      node.asElement.exists: element =>
        TaskList.isCheckbox(element) ||
          element.isElement(XmlElement.Ul) ||
          element.isElement(XmlElement.Ol)
    // Markdown processing turns FlexMark's `&nbsp;` into U+00A0; strip either form.
    val visible: String = PlainText.visible(Xml.element("span").setChildren(kept), skipNotes = false, skipTips = true)
    dropTaskSpacer(visible)

  private def dropTaskSpacer(text: String): String =
    val withoutEntity: String =
      if text.startsWith("&nbsp;") then text.substring("&nbsp;".length) else text
    withoutEntity.dropWhile(c => c == '\u00a0' || c.isWhitespace)
