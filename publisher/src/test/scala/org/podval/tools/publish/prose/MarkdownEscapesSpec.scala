package org.podval.tools.publish.prose

import org.scalatest.funsuite.AnyFunSuite

final class MarkdownEscapesSpec extends AnyFunSuite:
  test("every ASCII punctuation character is escapable") {
    val punctuation: String = """!"#$%&'()*+,-./:;<=>?@[\]^_`{|}~"""
    assert(punctuation.length == 32)
    assert(punctuation.forall(MarkdownEscapes.escapable))
  }

  test("letters, digits, whitespace, controls, and non-ASCII are not escapable") {
    val others: String = ('0' to '9').mkString + ('a' to 'z').mkString + ('A' to 'Z').mkString + " \t\n\u007f\u00e9\u05d0"
    assert(others.forall(ch => !MarkdownEscapes.escapable(ch)))
  }
