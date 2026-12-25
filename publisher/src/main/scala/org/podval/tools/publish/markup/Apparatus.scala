package org.podval.tools.publish.markup

import org.podval.tools.publish.util.NamedToken

private[publish] enum Apparatus extends NamedToken derives CanEqual:
  case Add, Del, See

  def settingName: String = s"apparatus-$token"

private[publish] object Apparatus:
  def fromToken(token: String): Option[Apparatus] =
    values.find(_.token == token)
