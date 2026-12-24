package org.podval.tools.publish.site

import org.podval.tools.publish.layout.SiteLayout
import org.podval.tools.publish.util.{Files, Http}
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.net.URI
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class SiteOutputSpec extends AnyFunSuite:
  private val config: String =
    """title: T
      |description: D
      |domain: t.test
      |author: A
      |email: a@t.test
      |""".stripMargin

  private val pdfPage: String =
    """---
      |title: Hello
      |pdf: true
      |---
      |Hello.
      |""".stripMargin

  private def options(dir: File, target: File): SiteOptions =
    SiteOptions(
      sourceDirectoryPath = dir.getAbsolutePath,
      targetDirectoryNameOpt = Some(target.getAbsolutePath),
      treatErrorsAsWarnings = true,
      logLevel = Level.WARN
    )

  private def withSite(page: String)(body: (File, File, Site) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-atomic")
    var site: Site = null
    try
      val dir: File = File(path.toFile, "src")
      dir.mkdirs()
      Files.write(File(dir, "_site_config.yml"), config)
      Files.write(File(dir, "index.md"), page)
      // Outside the source, so a marker planted in the target is not an input.
      val target: File = File(path.toFile, "_site")
      site = Site(options(dir, target))
      body(dir, target, site)
    finally
      if site != null then
        site.stopHttpServer()
        assert(!site.isServing)
      if NioFiles.exists(path) then
        NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))

  private def sidecar(target: File, name: String): File = File(target.getParentFile, name)

  test("second generate replaces the tree instead of merging") {
    withSite("Hello.\n"): (_, target, site) =>
      site.generate()
      val marker: File = File(target, "marker.txt")
      Files.write(marker, "old")
      site.generate()
      assert(!marker.exists)
      assert(File(target, "index.html").isFile)
      assert(!sidecar(target, SiteLayout.stagingDirectoryName(target.getName)).exists)
      assert(!sidecar(target, SiteLayout.previousDirectoryName(target.getName)).exists)
  }

  test("unknown config key leaves the generated target in place") {
    withSite("Hello.\n"): (dir, target, site) =>
      site.generate()
      val index: String = Files.read(File(target, "index.html"))
      Files.write(File(dir, "_site_config.yml"), config + "not-a-real-key: true\n")
      val caught: IllegalArgumentException = intercept[IllegalArgumentException]:
        Site(options(dir, target))
      assert(caught.getMessage.contains("not-a-real-key"), caught.getMessage)
      assert(Files.read(File(target, "index.html")) == index)
  }

  test("serve after a PDF listens on the public target") {
    withSite(pdfPage): (_, target, site) =>
      site.serve()
      assert(site.isServing)
      assert(!sidecar(target, SiteLayout.stagingDirectoryName(target.getName)).exists)
      val expected: Array[Byte] = NioFiles.readAllBytes(File(target, "index.html").toPath)
      val stream = URI.create(s"http://${Http.localhost}:${site.httpServerPort}/").toURL.openStream()
      val actual: Array[Byte] =
        try stream.readAllBytes()
        finally stream.close()
      assert(actual.sameElements(expected))
  }

  test("generate of a PDF site returns with no server") {
    withSite(pdfPage): (_, target, site) =>
      site.generate()
      assert(!site.isServing)
      assert(File(target, "index.pdf").isFile)
      assert(File(target, "index.html").isFile)
      assert(!sidecar(target, SiteLayout.stagingDirectoryName(target.getName)).exists)
  }

  test("a render-time unresolved link fails after errors.html and leaves the previous target") {
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-render-fail")
    var site: Site = null
    try
      val dir: File = File(path.toFile, "src")
      dir.mkdirs()
      Files.write(File(dir, "_site_config.yml"), config)
      Files.write(File(dir, "index.md"), "Hello.\n")
      val target: File = File(path.toFile, "_site")
      site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(target.getAbsolutePath),
        treatErrorsAsWarnings = false,
        logLevel = Level.WARN
      ))
      site.generate()
      val previous: String = Files.read(File(target, "index.html"))
      Files.write(File(dir, "index.md"), "See [missing](no-such-page).\n")
      val failed: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(target.getAbsolutePath),
        treatErrorsAsWarnings = false,
        logLevel = Level.WARN
      ))
      val thrown: IllegalStateException = intercept[IllegalStateException]:
        failed.generate()
      assert(thrown.getMessage == "There were errors")
      assert(Files.read(File(target, "index.html")) == previous)
    finally
      if site != null then site.stopHttpServer()
      if NioFiles.exists(path) then
        NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
  }

  test("treatErrorsAsWarnings writes render-time errors onto errors.html") {
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-render-warn")
    try
      val dir: File = File(path.toFile, "src")
      dir.mkdirs()
      Files.write(File(dir, "_site_config.yml"), config)
      Files.write(
        File(dir, "index.md"),
        """---
          |pdf: true
          |---
          |See [missing](no-such-page).
          |""".stripMargin
      )
      val target: File = File(path.toFile, "_site")
      Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(target.getAbsolutePath),
        treatErrorsAsWarnings = true,
        logLevel = Level.WARN
      )).generate()
      val errors: String = Files.read(File(target, "errors.html"))
      assert(errors.contains("no-such-page"), errors)
      assert(File(target, "index.pdf").isFile)
    finally
      if NioFiles.exists(path) then
        NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
  }
