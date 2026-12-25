package org.podval.tools.publish.prose

import org.scalatest.funsuite.AnyFunSuite
import ProseLayout.Token
import ProseLayout.Token.{Spaces, Word}

final class ProseLayoutSpec extends AnyFunSuite:
  private val sentences = ProseOptions(width = 120, sentencePerLine = true)
  private val wrapped = ProseOptions(width = 120, sentencePerLine = false)
  private def noLead(text: String, sentenceBreak: Boolean): Boolean = false

  private def lay(text: String): String = ProseLayout.layout(words(text), sentences, 0, "", noLead)

  private def words(text: String): List[Token] =
    text.split(" ").toList.flatMap: word =>
      if word.isEmpty then Nil else List(Word(word), Spaces(" "))
    .dropRight(1)

  test("sentences start on their own line") {
    val once: String = ProseLayout.layout(words("One two. Three four."), sentences, 0, "", noLead)
    assert(once == "One two.\nThree four.")
    val again: String = ProseLayout.layout(words(once.replace("\n", " ")), sentences, 0, "", noLead)
    assert(again == once)
  }

  test("sentence-per-line can be turned off") {
    val text: String = "One two. Three four."
    assert(ProseLayout.layout(words(text), wrapped, 0, "", noLead) == text)
  }

  test("abbreviations and versions are not sentence ends") {
    val text: String = "See e.g. this. See i.e. that. See etc. more. See vs. less. See Dr. Who. See e.g.) this. See Mr. Smith. Version 0.2.0 stays. Value 3.14 stays. Price 3.14. Next."
    val laid: String = ProseLayout.layout(words(text), sentences, 0, "", noLead)
    assert(laid.contains("See e.g. this."))
    assert(laid.contains("See Dr. Who."))
    assert(laid.contains("See e.g.) this."))
    assert(laid.contains("See Mr. Smith."))
    assert(!laid.contains("See Mr.\n"))
    assert(laid.contains("Version 0.2.0 stays."))
    assert(laid.contains("Value 3.14 stays."))
    assert(laid.contains("Price 3.14.\nNext."))
  }

  test("titles, initials, and dotted abbreviations stay in the sentence") {
    val text: String = "Thanks to Mrs. Blank for her services. My name is Jonas E. Smith. " +
      "J. R. R. Tolkien wrote it. I live in the U.S. How about you? At 5 a.m. Mr. Smith went to the bank."
    assert(lay(text) == List(
      "Thanks to Mrs. Blank for her services.",
      "My name is Jonas E. Smith.",
      "J. R. R. Tolkien wrote it.",
      "I live in the U.S. How about you?",
      "At 5 a.m. Mr. Smith went to the bank."
    ).mkString("\n"))
  }

  test("a parenthetical label stays on the sentence") {
    assert(lay("Why not? (2)") == "Why not? (2)")
    assert(lay("Why not? (2) Because it does.") == "Why not? (2)\nBecause it does.")
    assert(lay("Why not? (see above) Because it does.") == "Why not? (see above)\nBecause it does.")
    assert(lay("Why not? [12] (iii) Because.") == "Why not? [12] (iii)\nBecause.")
    assert(lay("Done. (See the note.) Next.") == "Done.\n(See the note.)\nNext.")
    assert(lay("Done. (see above) the rest stays.") == "Done. (see above) the rest stays.")
    val once: String = lay("Why not? (2) Because it does.")
    assert(lay(once.replace("\n", " ")) == once)
  }

  test("a one-word sentence stays on its own line") {
    assert(lay("Who? Why?") == "Who?\nWhy?")
  }

  test("I. before a capital ends the sentence") {
    assert(lay("We make a good team, you and I. Did you?") == "We make a good team, you and I.\nDid you?")
  }

  test("a lowercase letter and a period ends the sentence") {
    assert(lay("The mass is 82 g. Next sentence.") == "The mass is 82 g.\nNext sentence.")
    assert(lay("My name is Jonas E. Smith. Next.") == "My name is Jonas E. Smith.\nNext.")
  }

  test("лист is not a sentence end") {
    assert(lay("See «л. 72» today. Next.") == "See «л. 72» today.\nNext.")
    assert(lay("See л. 72 today. Next.") == "See л. 72 today.\nNext.")
    assert(lay("Он писал. Дальше.") == "Он писал.\nДальше.")
  }

  test("a wiki link starts a sentence") {
    val tokens: List[Token] = List(
      Word("Done."), Spaces(" "), Token.Atom("[[Note]]"), Spaces(" "), Word("continues.")
    )
    assert(ProseLayout.layout(tokens, sentences, 0, "", noLead) == "Done.\n[[Note]] continues.")
    val labeled: List[Token] = List(
      Word("Done."), Spaces(" "), Word("(see above)"), Spaces(" "), Token.Atom("[[note]]"),
      Spaces(" "), Word("continues.")
    )
    assert(ProseLayout.layout(labeled, sentences, 0, "", noLead) == "Done. (see above)\n[[note]] continues.")
  }

  test("closers stay on the sentence") {
    val laid: String = ProseLayout.layout(words("""Say "hi." Next. Say end.) Next. Say end?” Next."""), sentences, 0, "", noLead)
    assert(laid.startsWith("Say \"hi.\"\nNext."))
    assert(laid.contains("Say end.)\nNext."))
    assert(laid.contains("Say end?”\nNext."))
  }

  test("width wraps at the last space and width 0 does not") {
    val text: String = "alpha beta gamma"
    assert(ProseLayout.layout(words(text), ProseOptions(10, false), 0, "", noLead) == "alpha beta\ngamma")
    assert(ProseLayout.layout(words(text), ProseOptions(0, false), 0, "", noLead) == text)
  }

  test("pointed Hebrew counts grapheme clusters, not combining marks") {
    val pointed: String = "\u05D0\u05B8\u05DC\u05B6\u05E3"
    val plain: String = "\u05D0\u05DC\u05E3"
    assert(pointed.codePointCount(0, pointed.length) > plain.codePointCount(0, plain.length))
    assert(ProseLayout.columns(pointed) == ProseLayout.columns(plain))
    assert(ProseLayout.columns(pointed) == 3)
    val line: String = s"$plain $plain"
    assert(ProseLayout.layout(words(s"$pointed $pointed"), ProseOptions(7, false), 0, "", noLead) == s"$pointed $pointed")
    assert(ProseLayout.layout(words(line), ProseOptions(7, false), 0, "", noLead) == line)
  }

  test("an atom wider than the width stays whole") {
    val tokens: List[Token] = List(Word("see"), Spaces(" "), Token.Atom("https://example.test/very/long"))
    val laid: String = ProseLayout.layout(tokens, ProseOptions(8, false), 0, "", noLead)
    assert(laid.contains("https://example.test/very/long"))
    assert(!laid.contains("https://example\n"))
  }

  test("a lead-in stays on the previous line") {
    val ordered: String = ProseLayout.layout(
      words("Done. 1. Next item"), sentences, 0, "", (following, _) => MarkdownLeadIn.matches(following)
    )
    assert(!ordered.split("\n").exists(_.startsWith("1.")))
    val heading: String = ProseLayout.layout(
      words("Done. # Title here"), sentences, 0, "", (following, _) => MarkdownLeadIn.matches(following)
    )
    assert(heading == "Done. # Title here")
    assert(!heading.contains("\\"))
  }

  test("an unclosed label opener in a long paragraph does not exhaust the stack") {
    val tail: String = Seq.fill(60000)("word").mkString(" ")
    val laid: String = lay(s"End. (open $tail")
    assert(laid.startsWith("End. (open word"), laid.take(40))
  }

  test("a long box-drawing-free text has no box table") {
    val text: String = Seq.fill(60000)("line").mkString("\n")
    assert(!ProseLayout.hasBoxTable(text))
    assert(ProseLayout.hasBoxTable(text + "\n\u250c\u2500\u2500\u2510"))
  }

