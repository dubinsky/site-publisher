package org.podval.tools.publish.markup

import zio.blocks.schema.Schema

/** Collection `pageType`: manuscript recto/verso names (`000` / `000об`) vs book page numbers. */
enum PageType derives CanEqual:
  case Book
  case Manuscript
  /** Trimmed token that is neither `book` nor `manuscript`. Display uses manuscript rules. */
  case Unknown(token: String)

  def displayName(n: String): String = this match
    case Book => n
    case Manuscript | Unknown(_) => PageType.manuscriptDisplayName(n).getOrElse(n)

object PageType:
  val defaultName: String = "manuscript"
  val bookName: String = "book"

  // Manuscript is empty attribute text. StoreIndex.codec omits that attribute.
  given schema: Schema[PageType] = Schema[String].transform(
    to = raw => parse(Some(raw)),
    from = {
      case Book => bookName
      case Unknown(token) => token
      case Manuscript => ""
    }
  )

  def parse(value: Option[String]): PageType =
    value.map(_.trim).filter(_.nonEmpty) match
      case None => Manuscript
      case Some(name) if name == bookName => Book
      case Some(name) if name == defaultName => Manuscript
      case Some(token) => Unknown(token)

  private val frontSuffix: String = "-1"
  private val backSuffix: String = "-2"
  private val numberOfDigitsInName: Int = 3

  private def manuscriptDisplayName(n: String): Option[String] =
    val suffix: Option[(String, Boolean)] =
      if n.endsWith(frontSuffix) then Some((n.dropRight(frontSuffix.length), false))
      else if n.endsWith(backSuffix) then Some((n.dropRight(backSuffix.length), true))
      else None
    suffix.flatMap: (base, back) =>
      val digits: Int = base.takeWhile(_.isDigit).length
      val rest: String = base.drop(digits)
      Option.when(digits >= numberOfDigitsInName && (rest.isEmpty || rest == "a")):
        base + (if back then "об" else "")
