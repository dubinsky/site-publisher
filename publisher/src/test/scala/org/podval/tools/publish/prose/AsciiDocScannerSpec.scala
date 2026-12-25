package org.podval.tools.publish.prose

import org.scalatest.funsuite.AnyFunSuite
import ProseLayout.Token

final class AsciiDocScannerSpec extends AnyFunSuite:
  test("atoms and words come out in source order") {
    val tokens: List[Token] = AsciiDocScanner.tokens("see *bold* and link:a.html[a link] then `code` end")
    assert(tokens.map(ProseLayout.visible).mkString == "see *bold* and link:a.html[a link] then `code` end")
    assert(tokens.contains(Token.Atom("link:a.html[a link]")))
    assert(tokens.contains(Token.Atom("`code`")))
    assert(tokens.head == Token.Word("see"))
    assert(tokens.last == Token.Word("end"))
  }

  test("a footnote body keeps its glue and its words") {
    val tokens: List[Token] = AsciiDocScanner.tokens("a footnote:[one two] b")
    assert(tokens.map(ProseLayout.visible).mkString == "a footnote:[one two] b")
  }

  test("a paragraph of tens of thousands of words does not exhaust the stack") {
    val sentence: String = "word *bold* https://example.com/a. link:a.html[a link] "
    val text: String = sentence * 5000
    val tokens: List[Token] = AsciiDocScanner.tokens(text)
    assert(tokens.map(ProseLayout.visible).mkString == text)
    assert(tokens.count(_ == Token.Word("word")) == 5000)
  }
