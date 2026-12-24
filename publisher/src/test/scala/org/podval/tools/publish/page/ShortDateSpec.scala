package org.podval.tools.publish.page

import org.podval.tools.publish.site.{Site, SiteOptions}
import org.podval.tools.publish.util.{Date, Files}
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}
import java.time.LocalDate
import java.util.Locale

final class ShortDateSpec extends AnyFunSuite:
  test("rendered post dates use the site language locale") {
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-short-date")
    try
      val dir: File = path.toFile
      Files.write(File(dir, "_site_config.yml"),
        """title: Date Fixture
          |description: Short dates
          |domain: date.test
          |author: Test
          |email: test@date.test
          |lang: ru
          |""".stripMargin
      )
      Files.write(File(dir, "index.md"), "Home.\n")
      Files.write(File(dir, "_posts/2026-06-01-hello.md"),
        """---
          |title: Hello
          |---
          |Post.
          |""".stripMargin
      )
      val target: File = File(dir, "_site")
      Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(target.getAbsolutePath),
        treatErrorsAsWarnings = true,
        logLevel = Level.WARN
      )).generate()
      val expected: String = Date.Local(LocalDate.of(2026, 6, 1)).toShortString(Locale.forLanguageTag("ru"))
      val english: String = Date.Local(LocalDate.of(2026, 6, 1)).toShortString(Locale.US)
      val posts: String = Files.read(File(target, "posts.html"))
      val post: String = Files.read(File(target, "2026/06/01/hello.html"))
      assert(posts.contains(expected), posts)
      assert(!posts.contains(english), posts)
      assert(post.contains(expected), post)
      assert(!post.contains(english), post)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
  }
