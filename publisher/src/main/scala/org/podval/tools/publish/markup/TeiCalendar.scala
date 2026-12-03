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
