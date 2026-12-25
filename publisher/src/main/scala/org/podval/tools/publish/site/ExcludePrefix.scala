package org.podval.tools.publish.site

import org.podval.tools.publish.markup.Markup
import org.podval.tools.publish.path.Path
import java.util.Locale

final case class ExcludePrefix private (
  written: String,
  segments: Seq[String]
) derives CanEqual

object ExcludePrefix:
  /** Source-path prefix test shared by the graph and search. `archive` matches `archive/…`, not a published alias. */
  def excludes(prefixes: Seq[ExcludePrefix], source: Path): Boolean =
    prefixes.exists(prefix => source.path.startsWith(prefix.segments))

  private[site] def parse(field: String, raw: String): Either[String, ExcludePrefix] =
    val segments: Seq[String] = segmentsOf(raw)
    if segments.isEmpty then Left(s"$field entry is blank")
    else Right(ExcludePrefix(raw.trim, segments))

  // Not `fromHref`: that splits `my.topic` and strips `foo.yml`. Only a markup extension comes off.
  // `.` and `..` stay. This is not `Path.normalize`.
  private def segmentsOf(raw: String): Seq[String] =
    val parts: Seq[String] = raw.trim.split("/").toSeq.map(_.trim).filterNot(_.isEmpty)
    parts match
      case Seq() => Seq.empty
      case init :+ last =>
        val dot: Int = last.lastIndexOf('.')
        val name: String =
          if dot <= 0 then last
          else
            val ext: String = last.substring(dot + 1)
            if Markup.forExtension(ext.toLowerCase(Locale.ROOT)).isDefined then last.substring(0, dot) else last
        init :+ name
