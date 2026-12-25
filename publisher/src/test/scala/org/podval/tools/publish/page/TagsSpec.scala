package org.podval.tools.publish.page

import org.podval.tools.publish.TempSite
import org.podval.tools.publish.site.Site
import org.scalatest.funsuite.AnyFunSuite
import java.io.File

final class TagsSpec extends AnyFunSuite:
  private val siteConfig: String =
    """title: Tags Fixture
      |description: tag anchor tests
      |domain: tags.test
      |author: Test
      |email: test@tags.test
      |""".stripMargin

  private def withSite(files: Map[String, String])(body: (Site, File) => Unit): Unit =
    TempSite.withSite(files.updated("_site_config.yml", siteConfig))(body)

  private def html(target: File, relative: String): String = TempSite.html(target, relative)

  test("a spaced tag keeps the hyphen slug") {
    withSite(Map(
      "index.md" -> "Home.\n",
      "note.md" ->
        """---
          |title: Note
          |tags: [web services]
          |---
          |Note.
          |""".stripMargin
    )): (_, target) =>
      val tags: String = html(target, "tags.html")
      assert(tags.contains("""id="web-services""""), tags)
      assert(tags.contains("""href="/tags.html#web-services""""), tags)
      val page: String = html(target, "note.html")
      assert(page.contains("""href="/tags.html#web-services""""), page)
  }

  test("foo bar and foo-bar get distinct tag ids") {
    withSite(Map(
      "index.md" -> "Home.\n",
      "spaced.md" ->
        """---
          |title: Spaced
          |tags: [foo bar]
          |---
          |Spaced.
          |""".stripMargin,
      "hyphen.md" ->
        """---
          |title: Hyphen
          |tags: [foo-bar]
          |---
          |Hyphen.
          |""".stripMargin
    )): (_, target) =>
      val tags: String = html(target, "tags.html")
      assert(tags.contains("""id="foo-bar""""), tags)
      assert(tags.contains("""id="foo-bar-2""""), tags)
      assert(tags.contains("""href="/tags.html#foo-bar""""), tags)
      assert(tags.contains("""href="/tags.html#foo-bar-2""""), tags)
      val spaced: String = html(target, "spaced.html")
      val hyphen: String = html(target, "hyphen.html")
      assert(spaced.contains("""href="/tags.html#foo-bar""""), spaced)
      assert(hyphen.contains("""href="/tags.html#foo-bar-2""""), hyphen)
  }
