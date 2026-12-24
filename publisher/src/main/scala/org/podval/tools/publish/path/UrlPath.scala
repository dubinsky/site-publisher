package org.podval.tools.publish.path

import java.nio.ByteBuffer
import java.nio.charset.{CharacterCodingException, CodingErrorAction, StandardCharsets}

/** Percent-encoding for a URL that is about to be written.
  * `Path.toString` and `Path.publicPath` stay the written path.
  * `/` and a trailing `/` stay. A query and a `#fragment` are appended raw by [[encodeUrl]].
  */
object UrlPath:
  def encodePath(path: String): String =
    path.split("/", -1).map(encodeSegment).mkString("/")

  def encodeUrl(path: String, fragment: Option[String], query: Option[String] = None): String =
    encodePath(path) + query.getOrElse("") + fragment.fold("")(value => s"#$value")

  /** Decode each segment once, matching the Worker.
    * A decoded slash stays inside its segment as `%2F`.
    * A `%` that is not a UTF-8 escape fails the whole path.
    */
  def decodePath(path: String): Option[String] =
    path.split("/", -1).foldLeft(Option(List.empty[String])): (acc, segment) =>
      acc.flatMap(decoded => decodeSegment(segment).map(decoded :+ _))
    .map(_.mkString("/"))

  /** Lenient decode for an authored link. `%2F` becomes `/`. Invalid escapes stay as written. */
  def decodeLink(path: String): String =
    decodeSegmentLenient(path)

  def encodeAbsolute(url: String): String =
    val scheme: Int = url.indexOf("://")
    if scheme < 0 then encodePath(url)
    else
      val rest: String = url.substring(scheme + 3)
      val slash: Int = rest.indexOf('/')
      if slash < 0 then url
      else
        val prefix: String = url.substring(0, scheme + 3 + slash)
        val pathAndMore: String = rest.substring(slash)
        val (path, query) = pathAndMore.span(_ != '?')
        val (pathOnly, fragment) = path.span(_ != '#')
        prefix + encodePath(pathOnly) + query + fragment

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

  private def decodeSegment(segment: String): Option[String] =
    @scala.annotation.tailrec
    def rec(rest: String, acc: StringBuilder): Option[String] =
      if rest.isEmpty then Some(acc.toString)
      else if rest.head != '%' then
        val (plain: String, after: String) = rest.span(_ != '%')
        rec(after, acc.append(plain))
      else
        val (bytes: List[Byte], after: String) = takeEscapes(rest)
        if bytes.isEmpty then None
        else
          utf8(bytes.reverse.toArray) match
            case Some(text) => rec(after, acc.append(text.replace("/", "%2F")))
            case None => None
    rec(segment, new StringBuilder)

  private def decodeSegmentLenient(segment: String): String =
    @scala.annotation.tailrec
    def rec(rest: String, acc: StringBuilder): String =
      if rest.isEmpty then acc.toString
      else if rest.head != '%' then
        val (plain: String, after: String) = rest.span(_ != '%')
        rec(after, acc.append(plain))
      else
        val (bytes: List[Byte], after: String) = takeEscapes(rest)
        if bytes.isEmpty then rec(rest.drop(1), acc.append('%'))
        else
          utf8(bytes.reverse.toArray) match
            case Some(text) => rec(after, acc.append(text))
            case None => rec(after, acc.append(rest.take(rest.length - after.length)))
    rec(segment, new StringBuilder)

  private def takeEscapes(rest: String): (List[Byte], String) =
    @scala.annotation.tailrec
    def rec(left: String, bytes: List[Byte]): (List[Byte], String) =
      val token: String = left.take(3)
      val pair: String = token.drop(1)
      val high: Int = pair.headOption.fold(-1)(nibble)
      val low: Int = pair.drop(1).headOption.fold(-1)(nibble)
      if token.length == 3 && high >= 0 && low >= 0 then
        rec(left.drop(3), ((high << 4) | low).toByte :: bytes)
      else (bytes, left)
    rec(rest, Nil)

  private def nibble(c: Char): Int =
    if c >= '0' && c <= '9' then c - '0'
    else if c >= 'A' && c <= 'F' then c - 'A' + 10
    else if c >= 'a' && c <= 'f' then c - 'a' + 10
    else -1

  private def utf8(bytes: Array[Byte]): Option[String] =
    try
      val decoder = StandardCharsets.UTF_8.newDecoder()
      decoder.onMalformedInput(CodingErrorAction.REPORT)
      decoder.onUnmappableCharacter(CodingErrorAction.REPORT)
      Some(decoder.decode(ByteBuffer.wrap(bytes)).toString)
    catch
      case _: CharacterCodingException => None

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
