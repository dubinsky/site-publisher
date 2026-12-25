package org.podval.tools.publish.site

import org.podval.tools.publish.TempSite
import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File

final class MalformedConfigSpec extends AnyFunSuite:
  test("a malformed config names the publisher version") {
    TempSite.withTempDirectory("site-publisher-malformed-config"): dir =>
      Files.write(
        File(dir, "_site_config.yml"),
        """title: T
          |description: D
          |domain: t.test
          |author: A
          |email: a@t.test
          |not-a-real-key: true
          |""".stripMargin
      )
      val error: IllegalArgumentException = intercept[IllegalArgumentException] {
        Site(SiteOptions(
          sourceDirectoryPath = dir.getAbsolutePath,
          logLevel = Level.WARN
        ))
      }
      val message: String = error.getMessage
      assert(message.contains("Malformed Config (org.podval.tools.publisher unknown):"), message)
      assert(message.contains("not-a-real-key"), message)
  }
