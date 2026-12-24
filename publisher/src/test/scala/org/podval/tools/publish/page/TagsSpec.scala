package org.podval.tools.publish.page

import org.podval.tools.publish.site.{Site, SiteOptions}
import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class TagsSpec extends AnyFunSuite:
  private def withSite(files: Map[String, String])(body: (Site, File) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-tags")
    try
      val dir: File = path.toFile
      Files.write(
        File(dir, "_site_config.yml"),
        """title: Tags Fixture
          |description: tag anchor tests
          |domain: tags.test
          |author: Test
          |email: test@tags.test
          |""".stripMargin
      )
      files.foreach: (relative, content) =>
        Files.write(File(dir, relative), content)
      val target: File = File(dir, "_site")
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(target.getAbsolutePath),
        treatErrorsAsWarnings = true,
        logLevel = Level.WARN
      ))
      site.generate()
      body(site, target)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))

  private def html(target: File, relative: String): String =
    Files.read(File(target, relative)).replaceAll("\\s+", " ").replace("= ", "=")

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
