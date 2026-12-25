package org.podval.tools.publish.page

import org.podval.tools.publish.markup.{FrontMatter, Markup, PageErrorKind}
import org.podval.tools.publish.path.Path
import org.podval.tools.publish.prose.FrontMatterFence
import org.podval.tools.publish.site.Site
import org.podval.tools.publish.util.Files
import org.podval.xml.Xml
import java.io.File

enum MarkupRead derives CanEqual:
  /** Body parsed. Front matter may be empty because a front-matter error was already recorded. */
  case Parsed(frontMatter: FrontMatter, xml: Xml.Element)
  /** `detail` is `malformed $name: $error`, a newline, then the `xmlContent` string,
    * which is empty when the file bytes could not be read.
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
    recordErrors: Boolean = true,
    parsedXml: Option[Xml.Element] = None
  ): MarkupRead =
    site.log.debug(s"$message: $sourcePath")

    def record(kind: PageErrorKind, message: String, cause: Option[Throwable] = None): Unit =
      if recordErrors then site.error(sourcePath, kind, message, cause)

    val sourceFile: File = site.sourceFile(sourcePath)
    Files.readUtf8(sourceFile) match
      case Left(error) =>
        if firstReading then
          record(
            PageErrorKind.NotUtf8,
            s"not UTF-8 (${markup.name})",
            Some(error)
          )
        Malformed(FrontMatter.empty, s"malformed ${markup.name}: $error\n")
      case Right(sourceContent) =>
        FrontMatterFence.split(sourceContent) match
          case Left(failure) =>
            if firstReading then
              record(
                PageErrorKind.MalformedFrontMatter,
                s"Malformed FrontMatter: ${failure.reason}",
                Some(IllegalArgumentException(failure.reason))
              )
            Malformed(FrontMatter.empty, s"malformed front matter: ${failure.reason}\n")
          case Right((frontMatterInternalContent, content)) =>
            val frontMatterStandAloneContent: Option[String] =
              frontMatterStandAlone.map(site.sourceFile).flatMap: file =>
                Files.readUtf8(file) match
                  case Right(text) => Some(text)
                  case Left(error) =>
                    if firstReading then
                      record(
                        PageErrorKind.MalformedFrontMatter,
                        s"Malformed FrontMatter: not UTF-8",
                        Some(error)
                      )
                    None
            val standAloneBad: Boolean = frontMatterStandAlone.isDefined && frontMatterStandAloneContent.isEmpty

            if frontMatterInternalContent.isDefined && frontMatterStandAloneContent.isDefined && firstReading then
              record(
                PageErrorKind.AmbiguousFrontMatter,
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
                        PageErrorKind.InvalidAsset,
                        "asset: true is only valid in standalone front matter"
                      )
                    frontMatter
                  case Left(message) =>
                    if firstReading then
                      record(
                        PageErrorKind.MalformedFrontMatter,
                        s"Malformed FrontMatter: [$frontMatterContent]",
                        Some(IllegalArgumentException(message))
                      )
                    FrontMatter.empty

            val xmlString: String = markup.xmlContent(content, sourceFile)

            parsedXml match
              case Some(xml) =>
                Parsed(frontMatter, xml)
              case None =>
                markup.parse(content, sourceFile) match
                  case Right(xml) =>
                    Parsed(frontMatter, xml)
                  case Left(error) =>
                    if firstReading then
                      record(
                        PageErrorKind.MalformedXml,
                        s"malformed XML (${markup.name})",
                        Some(error)
                      )
                    Malformed(frontMatter, s"malformed ${markup.name}: $error\n$xmlString")
