package org.podval.tools.publish.markup

import org.podval.tools.publish.path.Path
import org.scalatest.funsuite.AnyFunSuite
import java.time.LocalDate

final class TaskQuerySpec extends AnyFunSuite:
  private val dec1: LocalDate = LocalDate.parse("2026-12-01")
  private val dec10: LocalDate = LocalDate.parse("2026-12-10")

  private def task(
    text: String,
    done: Boolean = false,
    due: Option[LocalDate] = None,
    priority: Int = TaskQuery.normalPriority
  ): TaskQuery.Listed =
    TaskQuery.Listed(text, done, due, priority, Path.fromHref("/note.html"))

  private def instructions(source: String): TaskQuery.Instructions =
    TaskQuery.parse(source) match
      case Right(result) => result
      case Left(error) => fail(error)

  test("due and priority are read from the line, and the higher mark wins") {
    assert(TaskQuery.dueDate("paint 📅 2026-12-01").contains(dec1))
    assert(TaskQuery.dueDate("no date").isEmpty)
    assert(TaskQuery.dueDate("bad 📅 2026-13-40").isEmpty)
    assert(TaskQuery.priority("call ⏫") == 1)
    assert(TaskQuery.priority("plain") == TaskQuery.normalPriority)
    assert(TaskQuery.priority("both 🔽 🔺") == 0)
  }

  test("the first sort is primary, undated tasks follow dated ones, and not done drops finished tasks") {
    val rows: Seq[TaskQuery.Listed] = Seq(
      task("a", due = Some(dec1)),
      task("b", due = Some(dec10), priority = 0),
      task("c", priority = 0),
      task("d"),
      task("finished", done = true, due = Some(dec1))
    )
    val byDue: Seq[String] =
      TaskQuery.select(instructions("not done\nsort by due\nsort by priority"), rows).map(_.text)
    assert(byDue == Seq("a", "b", "c", "d"))
    val byPriority: Seq[String] =
      TaskQuery.select(instructions("sort by priority\nsort by due"), rows).map(_.text)
    assert(byPriority == Seq("b", "c", "a", "finished", "d"))
  }

  test("Not Done is the same instruction, and an unknown line is an error") {
    assert(instructions("Not Done").notDone)
    assert(TaskQuery.parse("group by filename") == Left("unknown tasks instruction 'group by filename'"))
    val all: Seq[TaskQuery.Listed] = Seq(task("a"), task("b", done = true))
    assert(TaskQuery.select(instructions(""), all).map(_.text) == Seq("a", "b"))
  }
