package org.podval.tools.publish.prose

import org.podval.tools.publish.util.{Files, Ignore, ObsidianConfig, Options, PackageVersion}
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
    options.unknown(Set("width", "sentence-per-line", "include-drafts")) match
      case Some(name) =>
        Console.err.println(s"unknown option --$name")
        2
      case None =>
        parse(options, home)

  private def parse(options: Options, home: NioPath): Int =
    val parsed: Either[String, (ProseOptions, Boolean)] =
      for
        prose <- ProseOptions.from(options)
        includeDrafts <- options.booleanOption("include-drafts")
      yield (prose, includeDrafts)
    parsed match
      case Left(flag) =>
        Console.err.println(s"bad --$flag")
        2
      case Right(_) if options.positionals.isEmpty =>
        Console.err.println(
          "usage: pretty-print [--width=N] [--sentence-per-line=true|false] [--include-drafts=true|false] FILE..."
        )
        2
      case Right((prose, includeDrafts)) =>
        val skipped: Boolean = options.positionals.map: path =>
          val file: File = new File(path)
          val root: NioPath =
            try
              val absolute: NioPath = file.getAbsoluteFile.toPath
              if file.exists then absolute.toRealPath() else absolute
            catch case _: java.io.IOException =>
              file.getAbsoluteFile.toPath
          val ignore: Option[Ignore] = Option.when(file.isDirectory)(directoryIgnore(file, includeDrafts))
          visit(file, prose, home, root, named = true, ignore, path = Seq.empty)
        .exists(identity)
        if skipped then 1 else 0

  private def directoryIgnore(directory: File, includeDrafts: Boolean): Ignore =
    Ignore.load(
      directory.getAbsoluteFile,
      includeDrafts,
      ObsidianConfig.requireDailyNotes(
        directory.getAbsoluteFile,
        PackageVersion.of(classOf[ProsePrettyPrint.type])
      )
    )

  /** @return true when a considered file was skipped. */
  private def visit(
    file: File,
    options: ProseOptions,
    home: NioPath,
    root: NioPath,
    named: Boolean,
    ignore: Option[Ignore],
    path: Seq[String]
  ): Boolean =
    if !file.exists then
      skip(file.getPath, "unreadable")
      true
    else if (
      try !file.toPath.toRealPath().startsWith(root)
      catch case _: java.io.IOException => true
    ) then
      skip(file.getPath, "outside")
      true
    else if isMemory(file, home) then
      skip(file.getPath, "memory")
      true
    else if !named && ignore.exists: rules =>
      rules.isIgnored(rules.relativePath(path.dropRight(1), file.getName), file.isDirectory)
    then
      false
    else if file.isDirectory then
      // Name order, so a skipped sibling can sort before a file the walk must still reflow.
      Files.list(file).sortBy(_.getName).foldLeft(false): (skipped, child) =>
        val childSkipped: Boolean =
          visit(child, options, home, root, named = false, ignore, path :+ child.getName)
        skipped || childSkipped
    else
      val extension: Option[String] = Files.nameAndExtension(file.getName)._2
      SourceKind.classify[Nothing](extension) match
        case SourceKind.Prose(prose) =>
          formatFile(file, options, prose, named)
        case _ =>
          if named then
            skip(file.getPath, "not-prose")
            true
          else false

  private def formatFile(file: File, options: ProseOptions, prose: ProseFormatter, named: Boolean): Boolean =
    val ready: PrettyPrint.Prepared = PrettyPrint.prepared(file)
    ready.pass match
      case FrontMatterFence.Pass.BadUtf8 =>
        skip(file.getPath, "bad-utf8")
        true
      case FrontMatterFence.Pass.Asset =>
        if named then
          skip(file.getPath, "asset")
          true
        else false
      case FrontMatterFence.Pass.Format =>
        val text: String =
          ready.markup.getOrElse(throw IllegalStateException("Defect: format pass has no text"))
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
