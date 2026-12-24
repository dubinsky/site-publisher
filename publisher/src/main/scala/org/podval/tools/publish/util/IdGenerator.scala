package org.podval.tools.publish.util

final class IdGenerator(prefix: String):
  private var number: Int = 0

  def generate(): String =
    number = number + 1
    s"$prefix$number"

object IdGenerator:
  def toId(text: String): String =
    text.trim.split("\\s+").filter(_.nonEmpty).mkString("-")

  def unused(base: String, used: Set[String]): String =
    if !used.contains(base) then base
    else Iterator.from(2).map(n => s"$base-$n").dropWhile(used.contains).next()
