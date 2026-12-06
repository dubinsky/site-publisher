package org.podval.tools.publish.site

import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class DailyNotesSpec extends AnyFunSuite:
  private val config: String =
    """title: T
      |description: D
      |domain: t.test
      |author: A
      |email: a@t.test
      |""".stripMargin

  private def withTempDir(body: File => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-daily-notes")
    try body(path.toFile)
    finally NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))

  private def site(dir: File): Site =
    val target: File = File(dir, "_site")
    Site(SiteOptions(
      sourceDirectoryPath = dir.getAbsolutePath,
      targetDirectoryNameOpt = Some(target.getAbsolutePath),
      treatErrorsAsWarnings = true,
      logLevel = Level.WARN
    ))

  test("a nested daily-notes folder publishes the note and skips only that directory") {
    withTempDir: dir =>
      Files.write(File(dir, "_site_config.yml"), config)
      Files.write(File(dir, "index.md"), "Home.\n")
      Files.write(File(dir, ".obsidian/daily-notes.json"), """{"folder":"journal/daily"}""")
      Files.write(File(dir, "journal/daily/2020-10-23.md"), "Daily.\n")
      val built: Site = site(dir)
      built.generate()
      val note: File = File(dir, "_site/2020/10/23/index.html")
      val noteText: String = if note.isFile then Files.read(note) else ""
      assert(note.isFile && noteText.contains("Daily"), s"$note\n$noteText")
      val directories: Seq[String] =
        built.pages.pages.filter(_.isDirectory).map(_.path.toString)
      assert(!directories.contains("/journal/daily/index.html"), directories)
      assert(directories.contains("/journal/index.html"), directories)
      assert(!File(dir, "_site/journal/daily/index.html").exists)
  }

  test("bad daily-notes json throws after a valid config") {
    withTempDir: dir =>
      Files.write(File(dir, "_site_config.yml"), config)
      Files.write(File(dir, ".obsidian/daily-notes.json"), "{")
      val error: IllegalArgumentException = intercept[IllegalArgumentException] {
        site(dir)
      }
      val message: String = error.getMessage
      assert(message.contains("Malformed daily notes"), message)
      assert(message.contains("daily-notes.json"), message)
      assert(!message.contains("Malformed Config"), message)
  }

  test("a non-string folder throws malformed daily notes") {
    withTempDir: dir =>
      Files.write(File(dir, "_site_config.yml"), config)
      Files.write(File(dir, ".obsidian/daily-notes.json"), """{"folder":1}""")
      val error: IllegalArgumentException = intercept[IllegalArgumentException] {
        site(dir)
      }
      val message: String = error.getMessage
      assert(message.contains("Malformed daily notes"), message)
      assert(message.contains("folder is not a string"), message)
  }

  test("a bad config wins over a bad daily-notes file") {
    withTempDir: dir =>
      Files.write(
        File(dir, "_site_config.yml"),
        config + "not-a-real-key: true\n"
      )
      Files.write(File(dir, ".obsidian/daily-notes.json"), "{")
      val error: IllegalArgumentException = intercept[IllegalArgumentException] {
        site(dir)
      }
      val message: String = error.getMessage
      assert(message.contains("Malformed Config"), message)
      assert(!message.contains("Malformed daily notes"), message)
  }

  test("a missing daily-notes file still generates") {
    withTempDir: dir =>
      Files.write(File(dir, "_site_config.yml"), config)
      Files.write(File(dir, "index.md"), "Home.\n")
      val built: Site = site(dir)
      built.generate()
      assert(File(dir, "_site/index.html").isFile)
      assert(built.dailyNotesDirectory.isEmpty)
  }

  test("a drive-letter folder is not a relative path") {
    withTempDir: dir =>
      Files.write(File(dir, "_site_config.yml"), config)
      Files.write(File(dir, ".obsidian/daily-notes.json"), """{"folder":"C:notes"}""")
      val error: IllegalArgumentException = intercept[IllegalArgumentException] {
        site(dir)
      }
      val message: String = error.getMessage
      assert(message.contains("daily-notes.json folder is not a relative path"), message)
      assert(message.contains("C:notes"), message)
  }
