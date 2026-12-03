package org.podval.tools.publish.prose

import org.podval.tools.publish.page.FrontMatter
import org.podval.tools.publish.site.Ignore
import org.podval.tools.publish.util.{Files, Options}
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** Pretty-print Markdown and AsciiDoc files. Does not build a `Site`. */
object ProsePrettyPrint:
  private val defaultHome: NioPath = NioPath.of(sys.props("user.home"))

  def main(args: Array[String]): Unit =
    val code: Int = run(args)
    if code != 0 then sys.exit(code)

  def run(args: Array[String], home: NioPath = defaultHome): Int =
    val options: Options = Options(args, environmentVariablesPrefix = "SITE_PUBLISHER")
    ProseOptions.from(options) match
      case Left(flag) =>
        Console.err.println(s"bad --$flag")
        2
      case Right(_) if options.positionals.isEmpty =>
        Console.err.println("usage: pretty-print [--width=N] [--sentence-per-line=true|false] FILE...")
        2
      case Right(prose) =>
        val skipped: Boolean = options.positionals.map(path => visit(new File(path), prose, home)).exists(identity)
        if skipped then 1 else 0

  /** @return true when a considered file was skipped. */
  private def visit(
    file: File,
    options: ProseOptions,
    home: NioPath,
    ignore: Option[Ignore] = None,
    root: Option[NioPath] = None
  ): Boolean =
    if !file.exists then
      skip(file.getPath, "unreadable")
      true
    else if isMemory(file, home) then
      skip(relative(file), "memory")
      true
    else if file.isDirectory then
      val here: NioPath = Try(file.toPath.toRealPath()).getOrElse(file.toPath.toAbsolutePath)
      val rules: Ignore = ignore.getOrElse(Ignore.load(file, includeDrafts = false))
      val base: NioPath = root.getOrElse(here)
      val stream = NioFiles.list(file.toPath)
      try
        // `||` would skip the rest of the directory after the first failure.
        val children = stream.iterator.asScala.toSeq.sortBy(_.getFileName.toString)
        children.foldLeft(false): (failed, child) =>
          val childFile: File = child.toFile
          val childFailed: Boolean =
            if !inside(here, childFile) then
              skip(childFile.getPath, "outside")
              true
            else if rules.isIgnored(ignorePath(base, childFile), childFile.isDirectory) then
              false
            else
              visit(childFile, options, home, Some(rules), Some(base))
          failed || childFailed
      finally stream.close()
    else
      val extension: Option[String] = Files.nameAndExtension(file.getName)._2
      SourceKind.classify(extension) match
        case SourceKind.Prose(prose) =>
          formatFile(file, options, prose)
        case _ =>
          if ignore.isEmpty then
            skip(file.getPath, "not-prose")
            true
          else false

  private def formatFile(file: File, options: ProseOptions, prose: ProseFormatter): Boolean =
    Files.readUtf8(file) match
      case Left(_) =>
        skip(file.getPath, "bad-utf8")
        true
      case Right(text) =>
        val stem: String = Files.nameAndExtension(file.getName)._1
        val side: Option[File] = FrontMatter.standAloneExtensions
          .map(ext => new File(file.getParentFile, s"$stem.$ext"))
          .find(_.isFile)
        side.map(Files.readUtf8) match
          case Some(Left(_)) =>
            skip(file.getPath, "bad-utf8")
            true
          case decoded =>
            if FrontMatter.isAssetPassThrough(text, decoded.flatMap(_.toOption)) then
              skip(file.getPath, "asset")
              true
            else prose.format(text, options) match
              case Left(failure) =>
                skip(file.getPath, failure.reason)
                true
              case Right(output) =>
                if output != text then Files.replaceUtf8(file, output)
                val verb: String = if output == text then "unchanged" else "wrote"
                println(s"$verb ${file.getPath}")
                false

  private def ignorePath(root: NioPath, file: File): String =
    val relative: String = root.relativize(file.toPath.toAbsolutePath).toString.replace('\\', '/')
    s"/$relative"

  def isMemory(file: File, home: NioPath): Boolean =
    val root: NioPath = home.resolve(".grok").resolve("memory-v2")
    Try(file.toPath.toRealPath()).toOption.exists: real =>
      Try(root.toRealPath()).toOption.exists(real.startsWith)

  private def inside(root: NioPath, file: File): Boolean =
    Try(file.toPath.toRealPath()).toOption.exists(_.startsWith(root))

  private def relative(file: File): String = file.getPath

  private def skip(path: String, reason: String): Unit =
    Console.err.println(s"skipped $path: $reason")
