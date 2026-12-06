package org.podval.tools.publish.site

import org.podval.tools.publish.util.Ignore
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class IgnoreSpec extends AnyFunSuite:
  private val repositoryRoot: File =
    val anchor = getClass.getResource("/anchor.txt")
    require(anchor != null, "missing test resource /anchor.txt")
    File(anchor.toURI)
      .getParentFile
      .getParentFile
      .getParentFile
      .getParentFile

  private lazy val ignore: Ignore = Site(SiteOptions(
    sourceDirectoryPath = File(repositoryRoot, "src/test/site").getAbsolutePath,
    treatErrorsAsWarnings = true,
    logLevel = Level.WARN
  )).ignore

  test("*.bib is ignored at any depth; markup is not") {
    assert(ignore.isIgnored("/library.bib", false))
    assert(ignore.isIgnored("/paper/refs.bib", false))
    assert(ignore.isIgnored("/_bibliography.bib", false))
    assert(!ignore.isIgnored("/notes.md", false))
    assert(!ignore.isIgnored("/book.adoc", false))
    assert(!ignore.isIgnored("/about.html", false))
  }

  test("nested daily-notes prefixes are directories and are not ignored") {
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-daily-ignore")
    try
      val rules: Ignore = Ignore.load(
        path.toFile,
        includeDrafts = false,
        Some(Seq("_journal", "daily"))
      )
      val text: String = rules.rules
      val star: Int = text.indexOf("_*")
      val parent: Int = text.indexOf("!/_journal/\n")
      val child: Int = text.indexOf("!/_journal/daily/\n")
      assert(star >= 0 && parent > star && child > parent, text)
      assert(!rules.isIgnored("/_journal", true))
      assert(!rules.isIgnored("/_journal/daily", true))
      assert(!rules.isIgnored("/_journal/daily/2020-10-23.md", false))
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
  }
