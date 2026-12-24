package org.podval.tools.publish.page

import org.podval.tools.publish.markup.PageErrorKind
import org.podval.tools.publish.site.{Site, SiteOptions}
import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class StoreCycleSpec extends AnyFunSuite:
  private val config: String =
    """title: Store Cycle
      |description: cycle
      |domain: cycle.test
      |author: Test
      |email: test@cycle.test
      |""".stripMargin

  private val self: String =
    """<store>
      |  <file>index.xml</file>
      |</store>
      |""".stripMargin

  private def siteIn(files: Map[String, String], warnings: Boolean)(body: (Site, File) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-store-cycle")
    try
      val dir: File = path.toFile
      files.foreach: (relative, content) =>
        Files.write(File(dir, relative), content)
      val target: File = File(dir, "_site")
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(target.getAbsolutePath),
        treatErrorsAsWarnings = warnings,
        logLevel = Level.WARN
      ))
      body(site, target)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))

  private def once(text: String, needle: String): Unit =
    val at: Int = text.indexOf(needle)
    assert(at >= 0, text)
    assert(text.indexOf(needle, at + needle.length) < 0, text)

  test("a root store that lists its own index is one store cycle and a truncated tree") {
    siteIn(Map("_site_config.yml" -> config, "index.xml" -> self), warnings = true): (site, target) =>
      site.generate()
      val errors: String = Files.read(File(target, "errors.html"))
      once(errors, "store cycle: /index.xml -> /index.xml")
      val index: Page = site.pages.pages.find(_.sourcePath.exists(_.toString == "/index.xml")).get
      assert(site.errorLog.recorded(index.sourcePath.get, PageErrorKind.StoreCycle, "/index.xml -> /index.xml"))
      val treeFile: File = File(target, "index-collections.html")
      assert(treeFile.isFile, treeFile.toString)
      assert(Files.read(treeFile).contains("""href="/""""), Files.read(treeFile))
  }

  test("the library default fails the build instead of overflowing") {
    siteIn(Map("_site_config.yml" -> config, "index.xml" -> self), warnings = false): (site, _) =>
      val thrown: IllegalStateException = intercept[IllegalStateException]:
        site.generate()
      assert(thrown.getMessage == "There were errors")
  }

  test("an unparented ancestor records the self-listed index cycle") {
    siteIn(Map(
      "_site_config.yml" -> config,
      // `selector("mid")` is a catalog id. The directory segment is that same string.
      "_terms.xml" ->
        """<?xml version="1.0" encoding="UTF-8"?>
          |<Terms>
          |  <term id="mid" selector="yes">
          |    <name lang="en" n="mid"/>
          |  </term>
          |</Terms>
          |""".stripMargin,
      "top.xml" ->
        """<store>
          |  <by selector="mid"><file>index.xml</file></by>
          |</store>
          |""".stripMargin,
      "top/mid/index.xml" -> self
    ), warnings = true): (site, _) =>
      site.generate()
      val index: Page = site.pages.pages.find(_.sourcePath.exists(_.toString == "/top/mid/index.xml")).get
      val top: Page = site.pages.pages.find(_.sourcePath.exists(_.toString == "/top.xml")).get
      assert(top.store.get.boundChildren.contains(index))
      assert(site.errorLog.recorded(
        index.sourcePath.get,
        PageErrorKind.StoreCycle,
        "/top/mid/index.xml -> /top/mid/index.xml"
      ))
  }
