package org.podval.tools.publish.page

import org.podval.tools.publish.markup.Markup
import org.podval.tools.publish.site.{PageError, Path, Site}
import org.podval.tools.publish.util.Files
import org.podval.xml.{Xml, XmlParser}
import java.io.File

enum MarkupRead derives CanEqual:
  /** Body parsed. Front matter may be empty because a front-matter error was already recorded. */
  case Parsed(frontMatter: FrontMatter, xml: Xml.Element)
  /** File bytes or the markup parse failed.
    * `frontMatter` is what was recovered, or `FrontMatter.empty`.
    * `detail` is today's placeholder text (`malformed $name: $error`, then a newline, then the
    * body string, which is empty when the file itself could not be read).
    * This case does not carry an `Xml.Element`.
    */
  case Malformed(frontMatter: FrontMatter, detail: String)

object MarkupRead:
  def read(
    markup: Markup,
    site: Site,
    sourcePath: Path,
    frontMatterStandAlone: Option[Path],
    message: String,
    firstReading: Boolean,
    recordErrors: Boolean = true
  ): MarkupRead =
    site.log.debug(s"$message: $sourcePath")

    def record(kind: PageError.Kind, message: String, cause: Option[Throwable] = None): Unit =
      if recordErrors then site.error(sourcePath, kind, message, cause)

    val sourceFile: File = site.sourceFile(sourcePath)
    Files.readUtf8(sourceFile) match
      case Left(error) =>
        if firstReading then
          record(
            PageError.MalformedXml,
            s"malformed XML (${markup.name})",
            Some(error)
          )
        Malformed(FrontMatter.empty, s"malformed ${markup.name}: $error\n")
      case Right(sourceContent) =>
        val (frontMatterInternalContent: Option[String], content: String) = FrontMatter.split(sourceContent)
        val frontMatterStandAloneContent: Option[String] =
          frontMatterStandAlone.map(site.sourceFile).flatMap: file =>
            Files.readUtf8(file) match
              case Right(text) => Some(text)
              case Left(error) =>
                if firstReading then
                  record(
                    PageError.MalformedFrontMatter,
                    s"Malformed FrontMatter: not UTF-8",
                    Some(error)
                  )
                None
        val standAloneBad: Boolean = frontMatterStandAlone.isDefined && frontMatterStandAloneContent.isEmpty

        if frontMatterInternalContent.isDefined && frontMatterStandAloneContent.isDefined && firstReading then
          record(
            PageError.AmbiguousFrontMatter,
            s"Ambiguous FrontMatter: both internal [$frontMatterInternalContent] and standalone [$frontMatterStandAloneContent] found"
          )

        val frontMatterContent: Option[String] = frontMatterInternalContent.orElse(frontMatterStandAloneContent)

        val frontMatter: FrontMatter =
          if standAloneBad && frontMatterInternalContent.isEmpty then FrontMatter.empty
          else
            FrontMatter.parse(frontMatterContent) match
              case Right(frontMatter) =>
                if firstReading && frontMatter.asset && frontMatterInternalContent.isDefined then
                  record(
                    PageError.InvalidAsset,
                    "asset: true is only valid in standalone front matter"
                  )
                frontMatter
              case Left(error) =>
                if firstReading then
                  record(
                    PageError.MalformedFrontMatter,
                    s"Malformed FrontMatter: [$frontMatterContent]",
                    Some(error)
                  )
                FrontMatter.empty

        val xmlString: String = markup.xmlContent(content, sourceFile)

        XmlParser.parse(xmlString, isXml = markup.rendersToXml) match
          case Right(xml) =>
            Parsed(frontMatter, xml)
          case Left(error) =>
            if firstReading then
              record(
                PageError.MalformedXml,
                s"malformed XML (${markup.name})",
                Some(error)
              )
            Malformed(frontMatter, s"malformed ${markup.name}: $error\n$xmlString")
