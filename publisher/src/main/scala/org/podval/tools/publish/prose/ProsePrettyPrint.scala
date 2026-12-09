package org.podval.tools.publish.prose

import org.podval.tools.publish.page.FrontMatter
import org.podval.tools.publish.site.PrettyPrint
import org.podval.tools.publish.util.{Files, Options}
import org.slf4j.LoggerFactory
import java.io.File
import java.nio.file.Path as NioPath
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
  private def visit(file: File, options: ProseOptions, home: NioPath): Boolean =
    if !file.exists then
      skip(file.getPath, "unreadable")
      true
    else if isMemory(file, home) then
      skip(file.getPath, "memory")
      true
    else if file.isDirectory then
      val counts: PrettyPrint.Counts = PrettyPrint.walkDirectory(
        file,
        options,
        includeDrafts = false,
        LoggerFactory.getLogger(PrettyPrint.getClass)
      )
      counts.malformed > 0 || counts.badUtf8 > 0 || counts.outside > 0 ||
        counts.xmlSpace > 0 || counts.internalSubset > 0 || counts.unknownRoot > 0
    else
      val extension: Option[String] = Files.nameAndExtension(file.getName)._2
      SourceKind.classify[Nothing](extension) match
        case SourceKind.Prose(prose) =>
          formatFile(file, options, prose)
        case _ =>
          skip(file.getPath, "not-prose")
          true

  private def formatFile(file: File, options: ProseOptions, prose: ProseFormatter): Boolean =
    val markupRead = Files.readUtf8(file)
    val stem: String = Files.nameAndExtension(file.getName)._1
    val side: Option[File] = FrontMatter.standAloneExtensions
      .map(ext => new File(file.getParentFile, s"$stem.$ext"))
      .find(_.isFile)
    val sideRead = side.map(Files.readUtf8)
    FrontMatter.passThrough(markupRead, sideRead) match
      case FrontMatter.Pass.BadUtf8 =>
        skip(file.getPath, "bad-utf8")
        true
      case FrontMatter.Pass.Asset =>
        skip(file.getPath, "asset")
        true
      case FrontMatter.Pass.Format =>
        markupRead match
          case Left(_) =>
            skip(file.getPath, "bad-utf8")
            true
          case Right(text) =>
            prose.format(text, options) match
              case Left(failure) =>
                skip(file.getPath, failure.reason)
                true
              case Right(output) =>
                if output != text then Files.replaceUtf8(file, output)
                val verb: String = if output == text then "unchanged" else "wrote"
                println(s"$verb ${file.getPath}")
                false

  def isMemory(file: File, home: NioPath): Boolean =
    val root: NioPath = home.resolve(".grok").resolve("memory-v2")
    Try(file.toPath.toRealPath()).toOption.exists: real =>
      Try(root.toRealPath()).toOption.exists(real.startsWith)

  private def skip(path: String, reason: String): Unit =
    Console.err.println(s"skipped $path: $reason")
