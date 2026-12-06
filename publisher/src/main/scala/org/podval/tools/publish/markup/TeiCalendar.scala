package org.podval.tools.publish.markup

enum TeiCalendar derives CanEqual:
  case Julian, Gregorian

  def xmlId: String = this match
    case Julian => TeiDate.julianName
    case Gregorian => TeiDate.gregorianName

  def prose: String = this match
    case Julian => "Julian calendar"
    case Gregorian => "Gregorian calendar"

  def isJulian: Boolean = this == Julian

object TeiCalendar:
  def parse(raw: String): Either[String, TeiCalendar] =
    raw.trim match
      case name if name == Julian.xmlId => Right(Julian)
      case name if name == Gregorian.xmlId => Right(Gregorian)
      case other =>
        Left(s"Unknown tei-default-calendar '$other' (expected julian or gregorian)")
