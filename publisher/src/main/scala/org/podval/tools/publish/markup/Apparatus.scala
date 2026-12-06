package org.podval.tools.publish.markup

private[publish] enum Apparatus derives CanEqual:
  case Add, Del, See
  def token: String = this match
    case Add => "add"
    case Del => "del"
    case See => "see"

private[publish] object Apparatus:
  def fromToken(token: String): Option[Apparatus] =
    values.find(_.token == token)
