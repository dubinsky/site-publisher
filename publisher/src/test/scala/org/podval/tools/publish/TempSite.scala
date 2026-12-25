package org.podval.tools.publish

import org.podval.tools.publish.site.{Site, SiteOptions}
import org.podval.tools.publish.util.Files
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

/** Temp source tree, default `_site_config.yml`, generate, HTML read, and cleanup. */
object TempSite:
  val defaultConfig: String =
    """title: Test
      |description: test site
      |domain: test.example
      |author: Test
      |email: test@test.example
      |""".stripMargin

  def withSite(
    files: Map[String, String] = Map.empty,
    treatErrorsAsWarnings: Boolean = true,
    prefix: String = "site-publisher",
    prepare: File => Unit = _ => ()
  )(body: (Site, File) => Unit): Unit =
    withDirectory(files, treatErrorsAsWarnings, prefix, prepare): (site, _, target) =>
      site.generate()
      body(site, target)

  /** Same tree as `withSite`, without generate. Wrappers that only construct `Site` use this. */
  def withDirectory(
    files: Map[String, String] = Map.empty,
    treatErrorsAsWarnings: Boolean = true,
    prefix: String = "site-publisher",
    prepare: File => Unit = _ => (),
    prettyPrint: Boolean = false
  )(body: (Site, File, File) => Unit): Unit =
    withTempDirectory(prefix): dir =>
      write(dir, files)
      prepare(dir)
      val target: File = File(dir, "_site")
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(target.getAbsolutePath),
        treatErrorsAsWarnings = treatErrorsAsWarnings,
        logLevel = Level.WARN,
        prettyPrint = prettyPrint
      ))
      body(site, dir, target)

  def withTempDirectory(prefix: String = "site-publisher")(body: File => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory(prefix)
    try body(path.toFile)
    finally deleteTree(path)

  def write(dir: File, files: Map[String, String]): Unit =
    val written: Map[String, String] =
      if files.contains("_site_config.yml") then files
      else files.updated("_site_config.yml", defaultConfig)
    written.foreach: (relative, content) =>
      Files.write(File(dir, relative), content)

  def html(target: File, relative: String): String =
    htmlRaw(target, relative).replaceAll("\\s+", " ").replace("= ", "=")

  def htmlRaw(target: File, relative: String): String =
    val file: File = File(target, relative)
    assert(file.isFile, s"missing $relative under $target")
    Files.read(file)

  def deleteTree(path: NioPath): Unit =
    if NioFiles.exists(path) then
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
