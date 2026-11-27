package org.podval.tools.publish.site

import org.podval.tools.publish.util.{Files, SiteOptions}
import org.scalatest.funsuite.AnyFunSuite
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class MalformedConfigSpec extends AnyFunSuite:
  test("a malformed config names the publisher version") {
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-malformed-config")
    try
      val dir: File = path.toFile
      Files.write(
        File(dir, "_site_config.yml"),
        """title: T
          |description: D
          |url: http://t.test
          |author: A
          |email: a@t.test
          |not-a-real-key: true
          |""".stripMargin
      )
      val error: IllegalArgumentException = intercept[IllegalArgumentException] {
        Site(SiteOptions(
          sourceDirectoryPath = dir.getAbsolutePath,
          logLevelOpt = Some("WARN")
        ))
      }
      val message: String = error.getMessage
      assert(message.contains("Malformed Config (org.podval.tools.publisher unknown):"), message)
      assert(message.contains("not-a-real-key"), message)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
  }
