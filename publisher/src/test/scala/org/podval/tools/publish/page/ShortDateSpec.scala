package org.podval.tools.publish.page

import org.podval.tools.publish.TempSite
import org.podval.tools.publish.util.Date
import org.scalatest.funsuite.AnyFunSuite
import java.time.LocalDate
import java.util.Locale

final class ShortDateSpec extends AnyFunSuite:
  test("rendered post dates use the site language locale") {
    TempSite.withSite(Map(
      "_site_config.yml" ->
        """title: Date Fixture
          |description: Short dates
          |domain: date.test
          |author: Test
          |email: test@date.test
          |lang: ru
          |""".stripMargin,
      "index.md" -> "Home.\n",
      "_posts/2026-06-01-hello.md" ->
        """---
          |title: Hello
          |---
          |Post.
          |""".stripMargin
    )): (_, target) =>
      val expected: String = Date.Local(LocalDate.of(2026, 6, 1)).toShortString(Locale.forLanguageTag("ru"))
      val english: String = Date.Local(LocalDate.of(2026, 6, 1)).toShortString(Locale.US)
      val posts: String = TempSite.htmlRaw(target, "posts.html")
      val post: String = TempSite.htmlRaw(target, "2026/06/01/hello.html")
      assert(posts.contains(expected), posts)
      assert(!posts.contains(english), posts)
      assert(post.contains(expected), post)
      assert(!post.contains(english), post)
  }
