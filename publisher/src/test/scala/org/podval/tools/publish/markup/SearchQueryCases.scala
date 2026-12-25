package org.podval.tools.publish.markup

import org.podval.tools.publish.util.Json

/** Shared query table for `SearchQuerySpec` and the Node `search.js` parity spec. */
object SearchQueryCases:
  final case class Page(
    text: String,
    tags: Seq[String] = Nil,
    fileName: String = "note.md",
    sourcePath: String = "/note.md",
    tasks: Seq[(String, Boolean)] = Nil
  ):
    def hit: SearchQuery.Hit =
      SearchQuery.Hit(
        tokens = SearchQuery.tokens(text),
        tags = tags,
        fileName = fileName,
        sourcePath = sourcePath,
        tasks = tasks.map((task, done) => SearchQuery.TaskText(SearchQuery.tokens(task), done))
      )

    def recordJson: String =
      Json.obj(Seq(
        "text" -> Json.string(text),
        "file" -> Json.string(fileName),
        "source" -> Json.string(sourcePath),
        "tags" -> Json.arr(tags.map(Json.string)),
        "tasks" -> Json.arr(tasks.map: (task, done) =>
          Json.obj(Seq(
            "text" -> Json.string(task),
            "done" -> (if done then "true" else "false")
          ))
        )
      ))

  final case class Match(query: String, page: Page, accepts: Boolean)

  final case class Parse(query: String, ok: Boolean, words: Seq[String] = Nil)

  val both: Page = Page("meeting work notes")
  val either: Page = Page("meetup personal")
  val meetingOnly: Page = Page("meeting")
  val openCall: Page = Page("page", tasks = Seq("call the office" -> false, "file the form" -> true))
  val doneOnly: Page = Page("page", tasks = Seq("file the form" -> true))
  val split: Page = Page("page", tasks = Seq("call mom" -> false, "email dad" -> false))
  val pointed: String = "\u05E9\u05B8\u05C1\u05DC\u05D5\u05B9\u05DD"
  val plain: String = "\u05E9\u05DC\u05D5\u05DD"

  val matches: Seq[Match] = Seq(
    Match("meeting work", both, accepts = true),
    Match("meeting work", either, accepts = false),
    Match("meeting work OR meetup personal", both, accepts = true),
    Match("meeting work OR meetup personal", either, accepts = true),
    Match("meeting work OR meetup personal", meetingOnly, accepts = false),
    Match("meeting (work OR meetup) personal", Page("meeting work personal"), accepts = true),
    Match("meeting (work OR meetup) personal", Page("meeting work"), accepts = false),
    Match("\"star wars\"", Page("star wars"), accepts = true),
    Match("\"star wars\"", Page("star trek wars"), accepts = false),
    Match("star wars", Page("star trek wars"), accepts = true),
    Match("meeting -work", Page("meeting"), accepts = true),
    Match("meeting -work", Page("meeting work"), accepts = false),
    Match("meeting -(work meetup)", Page("meeting work"), accepts = true),
    Match("meeting -(work meetup)", Page("meeting work meetup"), accepts = false),
    Match("re-eh", Page("re eh elsewhere"), accepts = true),
    Match("re-eh", Page("re"), accepts = false),
    Match("task-todo:", openCall, accepts = true),
    Match("task-todo:call", openCall, accepts = true),
    Match("task-todo:call", doneOnly, accepts = false),
    Match("task-done:file", doneOnly, accepts = true),
    Match("task:call", openCall, accepts = true),
    Match("task-todo:", doneOnly, accepts = false),
    Match("-task-todo:", doneOnly, accepts = true),
    Match("task:(call OR email)", split, accepts = true),
    Match("task:(call email)", split, accepts = false),
    Match("tag:#work", Page("x", tags = Seq("work")), accepts = true),
    Match("tag:#work", Page("x", tags = Seq("work/meeting")), accepts = true),
    Match("tag:#work", Page("x", tags = Seq("myjob/work")), accepts = false),
    Match("file:.jpg", Page("x", fileName = "scan.jpg"), accepts = true),
    Match("file:.jpg", Page("x", fileName = "scan.png"), accepts = false),
    Match("path:\"Daily notes/2022-07\"", Page("x", sourcePath = "/Daily notes/2022-07/a.md"), accepts = true),
    Match("path:\"Daily notes/2022-07\"", Page("x", sourcePath = "/notes/a.md"), accepts = false),
    Match("line:mix", Page("line mix flour"), accepts = true),
    Match("line:mix", Page("mix"), accepts = false),
    Match(plain, Page(pointed), accepts = true),
    Match(pointed, Page(plain), accepts = true),
    Match(pointed, Page(pointed), accepts = true),
    Match(plain, Page("\u05E9\u05DC\u05DD"), accepts = false)
  )

  val parses: Seq[Parse] = Seq(
    Parse("task-todo:call", ok = true, words = Seq("call")),
    Parse("meeting -work", ok = true, words = Seq("meeting")),
    Parse("[aliases:Name]", ok = true, words = Seq("aliases", "name")),
    Parse(pointed, ok = true, words = Seq(plain)),
    Parse("\"star wars\"", ok = true, words = Seq("star", "wars")),
    Parse("\"star", ok = false),
    Parse("meeting (work", ok = false),
    Parse("meeting)", ok = false),
    Parse("", ok = false)
  )
