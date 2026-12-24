package org.podval.tools.publish.util

import org.scalatest.funsuite.AnyFunSuite

final class IdGeneratorSpec extends AnyFunSuite:
  test("toId trims and replaces spaces") {
    assert(IdGenerator.toId("  a b  ") == "a-b")
  }

  test("toId collapses newlines and tabs") {
    assert(IdGenerator.toId("a\nb\tc") == "a-b-c")
  }

  test("unused suffixes a colliding id") {
    assert(IdGenerator.unused("notes", Set("notes")) == "notes-2")
    assert(IdGenerator.unused("notes", Set("notes", "notes-2")) == "notes-3")
  }
