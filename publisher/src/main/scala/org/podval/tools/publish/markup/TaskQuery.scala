package org.podval.tools.publish.markup

import org.podval.tools.publish.path.Path
import java.time.LocalDate
import java.time.format.DateTimeParseException
import java.util.Locale

/** The Tasks-plugin instructions this vault writes: `done`, `not done`, `sort by due`, `sort by priority`. */
object TaskQuery:
  enum Sort derives CanEqual:
    case Due, Priority

  final case class Instructions(notDone: Boolean, done: Boolean, sorts: Seq[Sort])

  final case class Listed(
    text: String,
    done: Boolean,
    due: Option[LocalDate],
    priority: Int,
    href: Path
  )

  private val duePattern = "📅\\s*(\\d{4}-\\d{2}-\\d{2})".r

  /** Highest is 0. Normal, when the line has no priority mark, is 3. */
  private val priorityMarks: Seq[(String, Int)] = Seq(
    "🔺" -> 0,
    "⏫" -> 1,
    "🔼" -> 2,
    "🔽" -> 4,
    "⏬" -> 5
  )

  val normalPriority: Int = 3

  def parse(source: String): Either[String, Instructions] =
    val lines: Seq[String] =
      source.replace("\r\n", "\n").split("\n", -1).toSeq.map(_.trim).filter(_.nonEmpty)
    lines.foldLeft(Right(Instructions(false, false, Nil)): Either[String, Instructions]):
      case (Left(error), _) => Left(error)
      case (Right(acc), line) =>
        line.toLowerCase(Locale.ROOT) match
          case "not done" => Right(acc.copy(notDone = true))
          case "done" => Right(acc.copy(done = true))
          case "sort by due" => Right(acc.copy(sorts = acc.sorts :+ Sort.Due))
          case "sort by priority" => Right(acc.copy(sorts = acc.sorts :+ Sort.Priority))
          case _ => Left(s"unknown tasks instruction '$line'")

  def dueDate(text: String): Option[LocalDate] =
    duePattern.findFirstMatchIn(text).flatMap: matched =>
      try Some(LocalDate.parse(matched.group(1)))
      catch case _: DateTimeParseException => None

  /** Two marks on one line: the higher priority wins. */
  def priority(text: String): Int =
    val found: Seq[Int] = priorityMarks.collect:
      case (mark, rank) if text.contains(mark) => rank
    if found.isEmpty then normalPriority else found.min

  def select(instructions: Instructions, tasks: Seq[Listed]): Seq[Listed] =
    val filtered: Seq[Listed] = tasks.filter: task =>
      (!instructions.notDone || !task.done) && (!instructions.done || task.done)
    // The first sort instruction is the primary key, so later instructions are applied first.
    // A missing due date sorts after every dated task.
    instructions.sorts.reverse.foldLeft(filtered): (rows, sort) =>
      rows.sortWith(before(sort, _, _))

  private def before(sort: Sort, left: Listed, right: Listed): Boolean = sort match
    case Sort.Due =>
      (left.due, right.due) match
        case (Some(leftDate), Some(rightDate)) => leftDate.isBefore(rightDate)
        case (Some(_), None) => true
        case _ => false
    case Sort.Priority =>
      left.priority < right.priority
