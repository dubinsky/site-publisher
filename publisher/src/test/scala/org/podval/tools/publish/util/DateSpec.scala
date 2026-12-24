package org.podval.tools.publish.util

import org.scalatest.funsuite.AnyFunSuite
import java.time.LocalDate
import java.time.format.DateTimeFormatter
import java.util.Locale

final class DateSpec extends AnyFunSuite:
  test("short dates follow the given locale, not the JVM default") {
    val date: Date = Date.Local(LocalDate.of(2026, 6, 1))
    val previous: Locale = Locale.getDefault
    try
      Locale.setDefault(Locale.US)
      val russian: String = date.toShortString(Locale.forLanguageTag("ru"))
      val hebrew: String = date.toShortString(Locale.forLanguageTag("he"))
      val english: String = date.toShortString(Locale.US)
      assert(russian == expected("ru"), russian)
      assert(hebrew == expected("he"), hebrew)
      assert(english == "Jun 1, 2026", english)
      assert(russian != english, russian)
      assert(hebrew != english, hebrew)
    finally
      Locale.setDefault(previous)
  }

  private def expected(language: String): String =
    LocalDate.of(2026, 6, 1).format(
      DateTimeFormatter.ofPattern("LLL d, yyyy", Locale.forLanguageTag(language))
    )
