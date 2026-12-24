package org.podval.tools.publish.path

import java.nio.charset.StandardCharsets

/** Percent-encoding for a URL that is about to be written.
  * `Path.toString` and `Path.publicPath` stay the written path.
  * `/` and a trailing `/` stay. A query and a `#fragment` are appended raw by [[encodeUrl]].
  */
object UrlPath:
  def encodePath(path: String): String =
    path.split("/", -1).map(encodeSegment).mkString("/")

  def encodeUrl(path: String, fragment: Option[String], query: Option[String] = None): String =
    encodePath(path) + query.getOrElse("") + fragment.fold("")(value => s"#$value")

  private def encodeSegment(segment: String): String =
    @scala.annotation.tailrec
    def rec(rest: String, acc: List[String]): String =
      if rest.isEmpty then acc.reverse.mkString
      else
        val cp: Int = rest.codePointAt(0)
        rec(rest.substring(Character.charCount(cp)), encodeCodePoint(cp) :: acc)
    rec(segment, Nil)

  private def encodeCodePoint(cp: Int): String =
    if reserved(cp) then percentUtf8(cp) else new String(Character.toChars(cp))

  /** ASCII controls, space, and the delimiters that start a query, a fragment, or a markup break.
    * Letters, digits, `-._~`, sub-delimiters, `@`, and non-ASCII stay raw.
    */
  private def reserved(cp: Int): Boolean =
    cp <= 0x1f || cp == 0x7f || punctuation.contains(cp)

  private val punctuation: Set[Int] =
    Set(' ', '?', '#', '%', '"', '<', '>', '\\', '`', '{', '}', '|', '^').map(_.toInt)

  private def percentUtf8(cp: Int): String =
    new String(Character.toChars(cp)).getBytes(StandardCharsets.UTF_8)
      .map(byte => f"%%${byte & 0xff}%02X")
      .mkString
