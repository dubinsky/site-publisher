package org.podval.tools.publish.util

import org.eclipse.jgit.ignore.IgnoreNode
import org.eclipse.jgit.ignore.IgnoreNode.MatchResult
import org.podval.tools.publish.util.{Files, ObsidianConfig}
import java.io.{ByteArrayInputStream, File}

final class Ignore private (directory: File, includeDrafts: Boolean):
  val rules: String =
    fromGitIgnore ++
    Ignore.internal ++
    internalIncludes ++
    fromSiteIgnore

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
    "# internal un-ignore rules\n" ++
    s"!/${Ignore.postsDirectoryName}\n" ++
    (if includeDrafts then s"!/${Ignore.draftsDirectoryName}\n" else "") ++
    ObsidianConfig(directory).daysFolder.fold("")(name => s"!/$name\n") ++
    "\n"

  private val ignoreNode: IgnoreNode = new IgnoreNode()
  ignoreNode.parse(ByteArrayInputStream(rules.getBytes))

  def isIgnored(path: String, isDirectory: Boolean): Boolean =
    given CanEqual[MatchResult, MatchResult] = CanEqual.derived
    ignoreNode.isIgnored(path, isDirectory) == MatchResult.IGNORED

object Ignore:
  private val postsDirectoryName: String = "_posts"
  private val draftsDirectoryName: String = "_drafts"

  def load(directory: File, includeDrafts: Boolean): Ignore =
    new Ignore(directory, includeDrafts)

  private def internal: String =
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
