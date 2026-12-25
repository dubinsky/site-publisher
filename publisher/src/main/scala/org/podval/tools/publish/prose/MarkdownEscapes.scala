package org.podval.tools.publish.prose

/** CommonMark backslash escapes. */
private[prose] object MarkdownEscapes:
  /** ASCII punctuation: the characters `\` can escape. */
  def escapable(ch: Char): Boolean =
    (ch >= '!' && ch <= '/') || (ch >= ':' && ch <= '@') || (ch >= '[' && ch <= '`') || (ch >= '{' && ch <= '~')
