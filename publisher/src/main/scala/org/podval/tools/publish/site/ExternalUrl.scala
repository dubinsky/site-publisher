package org.podval.tools.publish.site

import java.net.{IDN, URI, URISyntaxException}
import java.nio.charset.StandardCharsets
import java.util.Locale
import scala.annotation.tailrec

/** An author-written `http`/`https` URL, rewritten to the ASCII form a request needs.
  * `java.net.URI` leaves a non-ASCII host unparsed (`getHost` is `null`) and rejects a space, `|`, `[`, and a bare `%`;
  * a reader's browser accepts all of them.
  */
object ExternalUrl:
  private val prefix: scala.util.matching.Regex = """(?is)(https?)://(.*)""".r

  def isHttp(raw: String): Boolean =
    prefix.matches(raw.trim)

  /** `None` when `raw` is not an `http`/`https` URL. The result has no fragment. */
  def normalize(raw: String): Option[Either[String, URI]] =
    raw.trim match
      case prefix(scheme, rest) => Some(build(scheme.toLowerCase(Locale.ROOT), rest))
      case _ => None

  private def build(scheme: String, rest: String): Either[String, URI] =
    val (beforeFragment: String, _) = rest.span(_ != '#')
    val (authority: String, tail: String) = beforeFragment.span(c => c != '/' && c != '?')
    val (userInfo: Option[String], hostPort: String) = splitUserInfo(authority)
    splitPort(hostPort).flatMap: (host, port) =>
      toAscii(host).flatMap: asciiHost =>
        val user: String = userInfo.fold("")(info => s"${encode(info)}@")
        val text: String = s"$scheme://$user$asciiHost${port.fold("")(p => s":$p")}${encode(tail)}"
        try
          val uri: URI = URI(text)
          if uri.getHost == null then Left("no valid host") else Right(uri)
        catch case e: URISyntaxException => Left(e.getReason)

  private def splitUserInfo(authority: String): (Option[String], String) =
    val at: Int = authority.lastIndexOf('@')
    if at < 0 then (None, authority) else (Some(authority.take(at)), authority.drop(at + 1))

  private def splitPort(hostPort: String): Either[String, (String, Option[String])] =
    if hostPort.startsWith("[") then
      val (host: String, after: String) = hostPort.span(_ != ']')
      val closed: String = host + after.take(1)
      after.drop(1) match
        case "" => Right((closed, None))
        case port if port.startsWith(":") => validPort(port.drop(1)).map(valid => (closed, valid))
        case _ => Left("invalid host")
    else
      val colon: Int = hostPort.lastIndexOf(':')
      if colon < 0 then Right((hostPort, None))
      else validPort(hostPort.drop(colon + 1)).map(valid => (hostPort.take(colon), valid))

  private def validPort(port: String): Either[String, Option[String]] =
    if port.isEmpty then Right(None)
    else if port.forall(c => c >= '0' && c <= '9') then Right(Some(port))
    else Left("invalid port")

  private def toAscii(host: String): Either[String, String] =
    if host.isEmpty then Left("no host")
    else if host.startsWith("[") then Right(host.toLowerCase(Locale.ROOT))
    else
      try Right(IDN.toASCII(host, IDN.ALLOW_UNASSIGNED).toLowerCase(Locale.ROOT))
      catch case _: IllegalArgumentException => Left("invalid host")

  // Everything outside RFC 3986 `unreserved`, `sub-delims`, `:`, `@`, `/`, `?` is percent-encoded as UTF-8, except a `%`
  // that already starts an escape.
  private def encode(text: String): String =
    @tailrec def rec(rest: String, acc: List[String]): String =
      if rest.isEmpty then acc.reverse.mkString
      else if rest.head == '%' && escape(rest) then rec(rest.drop(3), rest.take(3) :: acc)
      else
        val cp: Int = rest.codePointAt(0)
        rec(rest.drop(Character.charCount(cp)), encodeCodePoint(cp) :: acc)
    rec(text, Nil)

  private def escape(rest: String): Boolean =
    rest.length >= 3 && rest.slice(1, 3).forall(c => Character.digit(c, 16) >= 0 && c < 128)

  private def encodeCodePoint(cp: Int): String =
    if cp < 128 && allowed(cp.toChar) then cp.toChar.toString
    else
      new String(Character.toChars(cp)).getBytes(StandardCharsets.UTF_8)
        .map(byte => f"%%${byte & 0xff}%02X")
        .mkString

  private def allowed(c: Char): Boolean =
    c.isLetterOrDigit || "-._~!$&'()*+,;=:@/?".contains(c)
