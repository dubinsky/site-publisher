package org.podval.tools.publish.util

import org.eclipse.jgit.ignore.IgnoreNode
import org.eclipse.jgit.ignore.IgnoreNode.MatchResult
import org.podval.tools.publish.util.Files
import java.io.{ByteArrayInputStream, File}

final class Ignore private (
  directory: File,
  includeDrafts: Boolean,
  dailyNotes: Option[Seq[String]]
):
  private def fromGitIgnore: String =
    val gitIgnoreFile = File(directory, ".gitignore")
    if !gitIgnoreFile.exists
    then "# there is no '.gitignore' file\n"
    else "# from '.gitignore' file\n" ++ Files.read(gitIgnoreFile)

  private def fromSiteIgnore: String =
    val siteIgnoreFile = File(directory, "_site_ignore")
    if !siteIgnoreFile.exists
    then "# there is no '_site_ignore' file\n"
    else "# from '_site_ignore' file\n" ++ Files.read(siteIgnoreFile)

  private def internalIncludes: String =
    val dailyNotesRules: String = dailyNotes.fold(""): segments =>
      val prefixes: Seq[Seq[String]] =
        segments.indices.map(end => segments.take(end + 1)).toSeq
      prefixes.map(prefix => s"!/${prefix.mkString("/")}/\n").mkString
    "# internal un-ignore rules\n" ++
      s"!/${Ignore.postsDirectoryName}\n" ++
      (if includeDrafts then s"!/${Ignore.draftsDirectoryName}\n" else "") ++
      dailyNotesRules ++
      "\n"

  private val gitIgnoreNode: IgnoreNode = Ignore.parseNode(fromGitIgnore)
  private val laterNode: IgnoreNode = Ignore.parseNode(Ignore.internal ++ internalIncludes ++ fromSiteIgnore)
  private var nestedIgnoreNodes: List[(Seq[String], IgnoreNode, String)] = Nil
  loadNested(directory, Seq.empty)

  val rules: String =
    fromGitIgnore ++
    nestedIgnoreNodes.map(_._3).mkString ++
    Ignore.internal ++
    internalIncludes ++
    fromSiteIgnore

  def relativePath(segments: Seq[String], name: String): String =
    val prefix: String = if segments.isEmpty then "/" else segments.mkString("/", "/", "/")
    prefix + name

  def isIgnored(path: String, isDirectory: Boolean): Boolean =
    given CanEqual[MatchResult, MatchResult] = CanEqual.derived
    matchResult(path, isDirectory) == MatchResult.IGNORED

  private def matchResult(path: String, isDirectory: Boolean): MatchResult =
    given CanEqual[MatchResult, MatchResult] = CanEqual.derived
    val afterRoot: MatchResult = gitIgnoreNode.isIgnored(path, isDirectory)
    val afterNested: MatchResult = nestedIgnoreNodes.foldLeft(afterRoot):
      case (current, (segments, node, _)) =>
        Ignore.relativeTo(path, segments) match
          case None => current
          case Some(relative) =>
            val nested: MatchResult = node.isIgnored(relative, isDirectory)
            if nested == MatchResult.IGNORED || nested == MatchResult.NOT_IGNORED then nested else current
    val later: MatchResult = laterNode.isIgnored(path, isDirectory)
    if later == MatchResult.IGNORED || later == MatchResult.NOT_IGNORED then later else afterNested

  // Git does not descend into an ignored directory, so a nested `.gitignore` there is unread.
  // `.*` hides the `.gitignore` file itself; this walk still reads it.
  private def loadNested(dir: File, segments: Seq[String]): Unit =
    Files.list(dir).filter(_.isDirectory).foreach: child =>
      val childSegments: Seq[String] = segments :+ child.getName
      val childPath: String = relativePath(segments, child.getName)
      if !isIgnored(childPath, isDirectory = true) then
        val gitIgnoreFile: File = File(child, ".gitignore")
        if gitIgnoreFile.isFile then
          val text: String = Files.read(gitIgnoreFile)
          nestedIgnoreNodes = nestedIgnoreNodes :+ (
            childSegments,
            Ignore.parseNode(text),
            s"# from '${childSegments.mkString("/")}/.gitignore' file\n" ++ text
          )
        loadNested(child, childSegments)

object Ignore:
  val postsDirectoryName: String = "_posts"
  val draftsDirectoryName: String = "_drafts"

  def load(
    directory: File,
    includeDrafts: Boolean,
    dailyNotes: Option[Seq[String]]
  ): Ignore =
    new Ignore(directory, includeDrafts, dailyNotes)

  private def parseNode(rules: String): IgnoreNode =
    val node: IgnoreNode = IgnoreNode()
    node.parse(ByteArrayInputStream(rules.getBytes))
    node

  private def relativeTo(path: String, segments: Seq[String]): Option[String] =
    val prefix: String = segments.mkString("/", "/", "/")
    if path == prefix.dropRight(1) then Some("/")
    else if path.startsWith(prefix) then Some("/" + path.drop(prefix.length))
    else None

  private[util] val internal: String =
    """
      |# internal ignore rules
      |
      |/.jekyll-cache/
      |/.sass-cache/
      |/Gemfile
      |/Gemfile.lock
      |/LICENSE
      |/README.md
      |/README.adoc
      |build/
      |build.gradle
      |gradle.properties
      |/bundle/
      |/gradle/
      |/gradlew
      |/gradlew.bat
      |node_modules/
      |settings.gradle
      |src/
      |vendor/
      |
      |# special files
      |.*
      |_*
      |~*
      |\#*
      |*.bib
      |
      |""".stripMargin
