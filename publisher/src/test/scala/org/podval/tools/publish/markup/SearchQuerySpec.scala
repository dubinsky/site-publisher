package org.podval.tools.publish.markup

import org.scalatest.funsuite.AnyFunSuite

final class SearchQuerySpec extends AnyFunSuite:
  private def hit(
    text: String,
    tags: Seq[String] = Nil,
    fileName: String = "note.md",
    sourcePath: String = "/note.md",
    tasks: Seq[(String, Boolean)] = Nil
  ): SearchQuery.Hit =
    SearchQuery.Hit(
      tokens = SearchQuery.tokens(text),
      tags = tags,
      fileName = fileName,
      sourcePath = sourcePath,
      tasks = tasks.map((task, done) => SearchQuery.TaskText(SearchQuery.tokens(task), done))
    )

  private def parsed(query: String): SearchQuery.Parsed =
    SearchQuery.parse(query) match
      case Right(result) => result
      case Left(error) => fail(s"$query → $error")

  private def accept(query: String, page: SearchQuery.Hit): Unit =
    assert(SearchQuery.matches(parsed(query).node, page), query)

  private def reject(query: String, page: SearchQuery.Hit): Unit =
    assert(!SearchQuery.matches(parsed(query).node, page), query)

  test("words are AND, OR splits groups, and a phrase is adjacent") {
    val both: SearchQuery.Hit = hit("meeting work notes")
    val either: SearchQuery.Hit = hit("meetup personal")
    val meetingOnly: SearchQuery.Hit = hit("meeting")
    accept("meeting work", both)
    reject("meeting work", either)
    accept("meeting work OR meetup personal", both)
    accept("meeting work OR meetup personal", either)
    reject("meeting work OR meetup personal", meetingOnly)
    accept("meeting (work OR meetup) personal", hit("meeting work personal"))
    reject("meeting (work OR meetup) personal", hit("meeting work"))
    accept("\"star wars\"", hit("star wars"))
    reject("\"star wars\"", hit("star trek wars"))
    accept("star wars", hit("star trek wars"))
  }

  test("exclusion and a hyphenated word") {
    accept("meeting -work", hit("meeting"))
    reject("meeting -work", hit("meeting work"))
    accept("meeting -(work meetup)", hit("meeting work"))
    reject("meeting -(work meetup)", hit("meeting work meetup"))
    accept("re-eh", hit("re eh elsewhere"))
    reject("re-eh", hit("re"))
  }

  test("task operators are per task, and an empty argument means any task of that state") {
    val openCall: SearchQuery.Hit = hit("page", tasks = Seq("call the office" -> false, "file the form" -> true))
    val doneOnly: SearchQuery.Hit = hit("page", tasks = Seq("file the form" -> true))
    val split: SearchQuery.Hit = hit("page", tasks = Seq("call mom" -> false, "email dad" -> false))
    accept("task-todo:", openCall)
    accept("task-todo:call", openCall)
    reject("task-todo:call", doneOnly)
    accept("task-done:file", doneOnly)
    accept("task:call", openCall)
    reject("task-todo:", doneOnly)
    accept("-task-todo:", doneOnly)
    accept("task:(call OR email)", split)
    reject("task:(call email)", split)
    assert(parsed("task-todo:call").words == Seq("call"))
    assert(parsed("meeting -work").words == Seq("meeting"))
  }

  test("tag, file, and path") {
    accept("tag:#work", hit("x", tags = Seq("work")))
    accept("tag:#work", hit("x", tags = Seq("work/meeting")))
    reject("tag:#work", hit("x", tags = Seq("myjob/work")))
    accept("file:.jpg", hit("x", fileName = "scan.jpg"))
    reject("file:.jpg", hit("x", fileName = "scan.png"))
    accept("path:\"Daily notes/2022-07\"", hit("x", sourcePath = "/Daily notes/2022-07/a.md"))
    reject("path:\"Daily notes/2022-07\"", hit("x", sourcePath = "/notes/a.md"))
  }

  test("an unsupported operator stays words") {
    accept("line:mix", hit("line mix flour"))
    reject("line:mix", hit("mix"))
    assert(parsed("[aliases:Name]").words == Seq("aliases", "name"))
  }

  test("a broken query is an error") {
    assert(SearchQuery.parse("\"star").isLeft)
    assert(SearchQuery.parse("meeting (work").isLeft)
    assert(SearchQuery.parse("meeting)").isLeft)
    assert(SearchQuery.parse("").isLeft)
  }
