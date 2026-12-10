package org.podval.tools.publish.prose

import org.podval.tools.publish.markup.{FrontMatter, Markup, XmlMarkup, XmlRoot}
import org.podval.tools.publish.util.{Files, Ignore, ObsidianConfig}
import org.podval.xml.{Xml, XmlParser}
import org.slf4j.Logger
import java.io.File
import java.nio.charset.CharacterCodingException
import java.nio.file.Path as NioPath

/** Rewrite authored TEI, DocBook, Markdown, and AsciiDoc sources in place. Does not load the page graph. */
object PrettyPrint:
  /** Does not construct `Site`. `includeDrafts` is the site pretty-print option. */
  def walkDirectory(
    directory: File,
    proseOptions: ProseOptions,
    includeDrafts: Boolean,
    log: Logger
  ): Counts =
    val root: File = directory.getAbsoluteFile
    val source: Source = Source(
      directory = root,
      ignore = Ignore.load(
        root,
        includeDrafts,
        ObsidianConfig.requireDailyNotes(
          root,
          ObsidianConfig.packageVersion(classOf[PrettyPrint.type])
        )
      ),
      log = log,
      proseOptions = proseOptions
    )
    walk(source, root.toPath.toRealPath(), Seq.empty, root, Counts())

  private final case class Source(
    directory: File,
    ignore: Ignore,
    log: Logger,
    proseOptions: ProseOptions
  )

  private[prose] final case class Prepared(
    pass: FrontMatterFence.Pass,
    markup: Either[CharacterCodingException, String],
    failed: Option[(File, CharacterCodingException)]
  )

  private[prose] def prepared(file: File): Prepared =
    val markup = Files.readUtf8(file)
    val stem: String = Files.nameAndExtension(file.getName)._1
    val side: Option[File] = FrontMatter.standAloneExtensions
      .map(ext => new File(file.getParentFile, s"$stem.$ext"))
      .find(_.isFile)
    val sideRead = side.map(Files.readUtf8)
    val pass: FrontMatterFence.Pass = FrontMatterFence.passThrough(markup, sideRead)
    val failed = pass match
      case FrontMatterFence.Pass.BadUtf8 =>
        side.zip(sideRead).collect:
          case (sideFile, Left(error)) => (sideFile, error)
        .orElse(markup.left.toOption.map(error => (file, error)))
      case _ => None
    Prepared(pass, markup, failed)

  private def walk(
    source: Source,
    root: NioPath,
    path: Seq[String],
    directory: File,
    counts: Counts
  ): Counts =
    if !inside(root, directory) then
      warn(source, directory, "path realpath is outside the source directory")
      counts.incOutside
    else
      Files.list(directory).foldLeft(counts): (acc, child) =>
        val ignored: Boolean =
          source.ignore.isIgnored(source.ignore.relativePath(path, child.getName), child.isDirectory)
        if ignored then
          source.log.debug(s"Ignored: $child")
          acc
        else if child.isDirectory then
          walk(source, root, path :+ child.getName, child, acc)
        else
          acc.plus(file(source, root, child))

  private def file(source: Source, root: NioPath, child: File): Counts =
    val extension: Option[String] = Files.nameAndExtension(child.getName)._2
    SourceKind.classify[Nothing](extension) match
      case SourceKind.Other =>
        Counts()
      case kind =>
        if !inside(root, child) then
          warn(source, child, "path realpath is outside the source directory")
          Counts().incConsidered.incOutside
        else
          val ready: Prepared = prepared(child)
          ready.pass match
            case FrontMatterFence.Pass.BadUtf8 =>
              ready.failed.foreach: (failed, error) =>
                warn(source, failed, error.getMessage)
              Counts().incConsidered.incBadUtf8
            case FrontMatterFence.Pass.Asset =>
              source.log.debug(s"asset pass-through: ${relative(source, child)}")
              Counts()
            case FrontMatterFence.Pass.Format =>
              format(
                source,
                child,
                kind,
                ready.markup.getOrElse(throw IllegalStateException("Defect: format pass has no text"))
              )

  private def format(source: Source, file: File, kind: SourceKind[Nothing], text: String): Counts =
    val relativePath: String = relative(source, file)
    kind match
      case SourceKind.Prose(prose) => formatProse(source, file, relativePath, text, prose)
      case SourceKind.XmlUnclassified | SourceKind.Xml(_) | SourceKind.Other =>
        formatXml(source, file, relativePath, text)

  private def formatProse(
    source: Source,
    file: File,
    relativePath: String,
    text: String,
    prose: ProseFormatter
  ): Counts =
    val kind: Counts = prose.kind match
      case ProseKind.Markdown => Counts(markdown = 1)
      case ProseKind.AsciiDoc => Counts(asciidoc = 1)
    prose.format(text, source.proseOptions) match
      case Left(failure) =>
        warn(source, file, failure.reason)
        Counts().incConsidered.incMalformed
      case Right(output) =>
        finish(source, file, relativePath, text, output, kind)

  private def formatXml(source: Source, file: File, relativePath: String, text: String): Counts =
    peelFrontMatter(text) match
      case Left(failure) =>
        warn(source, file, failure.reason)
        Counts().incConsidered.incMalformed
      case Right((rawPrefix, body)) =>
        if body.contains("xml:space") then
          warn(source, file, "xml:space")
          Counts().incConsidered.incXmlSpace
        else if internalSubset(body) then
          warn(source, file, "doctype internal subset")
          Counts().incConsidered.incInternalSubset
        else XmlParser.parseXmlDocument(body) match
          case Left(error) =>
            warn(source, file, error.toString)
            Counts().incConsidered.incMalformed
          case Right(document) =>
            val localName: String = document.root.getName.localName
            SourceKind.classify(Some(XmlMarkup.extension), Some(localName), Markup.forElement) match
              case SourceKind.Xml(markup) =>
                val rendered: String = markup.xmlWriterConfig.render(document)
                val output: String = rawPrefix + rendered
                finish(source, file, relativePath, text, output, kindOf(document.root))
              case _ =>
                warn(source, file, s"unknown root ${document.root.getName.qName}")
                Counts().incConsidered.incUnknownRoot

  private def finish(
    source: Source,
    file: File,
    relativePath: String,
    text: String,
    output: String,
    kind: Counts
  ): Counts =
    if output == text then
      source.log.debug(s"unchanged $relativePath")
      Counts().incConsidered.incUnchanged.plus(kind)
    else
      Files.replaceUtf8(file, output)
      source.log.info(s"pretty-print $relativePath")
      Counts().incConsidered.incWrote.plus(kind)

  def peelFrontMatter(raw: String): Either[ProseFailure, (String, String)] =
    FrontMatterFence.withoutFence(raw)

  private def internalSubset(body: String): Boolean =
    val start: Int = body.indexOf("<!DOCTYPE")
    if start < 0 then false
    else
      val end: Int = body.indexOf('>', start)
      end >= 0 && body.substring(start, end).contains('[')

  private def kindOf(root: Xml.Element): Counts =
    XmlRoot.of(root.getName.localName) match
      case Some(XmlRoot.Tei) => Counts(tei = 1)
      case Some(XmlRoot.Store) => Counts(store = 1)
      case Some(XmlRoot.EntityList) => Counts(entityList = 1)
      case Some(XmlRoot.Entity(_)) => Counts(entity = 1)
      case Some(XmlRoot.DocBook) => Counts(docbook = 1)
      case None =>
        throw IllegalStateException(
          s"Defect: ${root.getName.localName} passed Markup.forElement but has no XmlRoot"
        )

  private def inside(root: NioPath, file: File): Boolean =
    try file.toPath.toRealPath().startsWith(root)
    catch case _: java.io.IOException => false

  private def relative(source: Source, file: File): String =
    source.directory.toPath.relativize(file.toPath).toString

  private def warn(source: Source, file: File, cause: String): Unit =
    source.log.warn(s"skip ${relative(source, file)}: $cause")

  final case class Counts(
    considered: Int = 0,
    wrote: Int = 0,
    unchanged: Int = 0,
    malformed: Int = 0,
    unknownRoot: Int = 0,
    xmlSpace: Int = 0,
    internalSubset: Int = 0,
    badUtf8: Int = 0,
    outside: Int = 0,
    tei: Int = 0,
    store: Int = 0,
    entityList: Int = 0,
    entity: Int = 0,
    docbook: Int = 0,
    markdown: Int = 0,
    asciidoc: Int = 0
  ):
    def plus(other: Counts): Counts = Counts(
      considered = considered + other.considered,
      wrote = wrote + other.wrote,
      unchanged = unchanged + other.unchanged,
      malformed = malformed + other.malformed,
      unknownRoot = unknownRoot + other.unknownRoot,
      xmlSpace = xmlSpace + other.xmlSpace,
      internalSubset = internalSubset + other.internalSubset,
      badUtf8 = badUtf8 + other.badUtf8,
      outside = outside + other.outside,
      tei = tei + other.tei,
      store = store + other.store,
      entityList = entityList + other.entityList,
      entity = entity + other.entity,
      docbook = docbook + other.docbook,
      markdown = markdown + other.markdown,
      asciidoc = asciidoc + other.asciidoc
    )

    def incConsidered: Counts = copy(considered = considered + 1)
    def incWrote: Counts = copy(wrote = wrote + 1)
    def incUnchanged: Counts = copy(unchanged = unchanged + 1)
    def incMalformed: Counts = copy(malformed = malformed + 1)
    def incUnknownRoot: Counts = copy(unknownRoot = unknownRoot + 1)
    def incXmlSpace: Counts = copy(xmlSpace = xmlSpace + 1)
    def incInternalSubset: Counts = copy(internalSubset = internalSubset + 1)
    def incBadUtf8: Counts = copy(badUtf8 = badUtf8 + 1)
    def incOutside: Counts = copy(outside = outside + 1)

    def summary: String =
      s"pretty-print considered $considered, wrote $wrote, unchanged $unchanged, " +
        s"malformed $malformed, unknown-root $unknownRoot, xml-space $xmlSpace, " +
        s"internal-subset $internalSubset, bad-utf8 $badUtf8, outside $outside, " +
        s"tei $tei, store $store, entity-list $entityList, entity $entity, docbook $docbook, " +
        s"markdown $markdown, asciidoc $asciidoc"
