package org.podval.tools.publish.util

import java.util.Locale

/** Published token for an enum whose cases spell the token as the lowercased name. */
private[publish] trait NamedToken:
  this: scala.reflect.Enum =>
  def token: String = productPrefix.toLowerCase(Locale.ROOT)
