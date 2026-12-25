package org.podval.tools.publish.util

import org.podval.tools.publish.path.Path
import org.scalatest.funsuite.AnyFunSuite
import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.{Files as NioFiles, Path as NioPath}
import java.time.Instant

final class GitSpec extends AnyFunSuite:
  test("github origin urls drop userinfo and .git") {
    assert(Git.githubWeb("git@github.com:opentorah/alter-rebbe.org.git")
      .contains("https://github.com/opentorah/alter-rebbe.org"))
    assert(Git.githubWeb("ssh://git@github.com/owner/repo.git")
      .contains("https://github.com/owner/repo"))
    assert(Git.githubWeb("https://github.com/owner/repo")
      .contains("https://github.com/owner/repo"))
    val token: String = "https://x-access-token:ghs_secret@github.com/owner/repo.git"
    val web: String = Git.githubWeb(token).get
    assert(web == "https://github.com/owner/repo")
    assert(!web.contains("ghs_secret"))
    assert(!web.contains("x-access-token"))
    assert(Git.githubWeb("https://gitlab.com/owner/repo.git").isEmpty)
    assert(Git.githubWeb("git@gitlab.com:owner/repo.git").isEmpty)
    assert(Git.githubWeb("").isEmpty)
  }

  test("repo path keeps the source directory under the work tree") {
    assert(Git.repoRelative("", "/index.md") == "index.md")
    assert(Git.repoRelative("docs", "/index.md") == "docs/index.md")
    assert(Git.repoRelative("publisher/src/test/site", "/notes.md") ==
      "publisher/src/test/site/notes.md")
  }

  test("branch is HEAD, else the Actions branch, else origin/HEAD") {
    assert(Git.branchName(Some("refs/heads/master"), None, None, Some("main")).contains("master"))
    assert(Git.branchName(
      fullBranch = Some("0123456789abcdef"),
      githubRef = Some("refs/heads/master"),
      githubRefName = Some("master"),
      originHead = Some("main")
    ).contains("master"))
    assert(Git.branchName(
      fullBranch = Some("0123456789abcdef"),
      githubRef = Some("refs/tags/v1"),
      githubRefName = Some("v1"),
      originHead = Some("master")
    ).contains("master"))
    assert(Git.branchName(
      fullBranch = Some("0123456789abcdef"),
      githubRef = Some("refs/pull/28/merge"),
      githubRefName = Some("28/merge"),
      originHead = Some("master"),
      githubHeadRef = Some("cursor/feature")
    ).contains("cursor/feature"))
    assert(Git.branchName(
      fullBranch = Some("0123456789abcdef"),
      githubRef = Some("refs/pull/28/merge"),
      githubRefName = Some("28/merge"),
      originHead = Some("master"),
      githubHeadRef = Some("  ")
    ).contains("master"))
    assert(Git.branchName(None, None, None, None).isEmpty)
  }

  test("commit url pins the build HEAD and the icon stays on the branch tip") {
    val anchor = getClass.getResource("/anchor.txt")
    require(anchor != null, "missing test resource /anchor.txt")
    val module: File = File(anchor.toURI)
      .getParentFile
      .getParentFile
      .getParentFile
      .getParentFile
    val git: Git = Git(module.getParentFile)
    try
      val sha: String = git.head.get.sha
      val pinned: String = git.commitBlobUrl(Path.fromHref("/README.adoc")).get
      assert(pinned.contains(s"/blob/$sha"), pinned)
      val tip: String = git.blobUrl(Path.fromHref("/README.adoc")).get
      assert(tip.contains("/blob/"), tip)
      assert(!tip.contains(sha), tip)
    finally
      git.close()
  }

  test("git path encoding keeps slashes") {
    assert(Git.encodeGitPath("archive/rgia/071.xml") == "archive/rgia/071.xml")
    assert(Git.encodeGitPath("name/Павел I.xml").contains("%20"))
    assert(!Git.encodeGitPath("feature/foo").contains("%2F"))
  }

  test("modificationDate is the last commit that touched the file") {
    withRepo: root =>
      write(root, "first.md", "one\n")
      commit(root, "first", "2020-01-01T00:00:00Z")
      write(root, "second.md", "two\n")
      commit(root, "second", "2020-06-01T00:00:00Z")
      val git: Git = Git(root.toFile)
      try
        assert(git.modificationDate(Path.fromHref("/first.md")).contains(Instant.parse("2020-01-01T00:00:00Z")))
        assert(git.modificationDate(Path.fromHref("/second.md")).contains(Instant.parse("2020-06-01T00:00:00Z")))
      finally
        git.close()
  }

  test("a shallow clone omits modificationDate") {
    withRepo: root =>
      write(root, "first.md", "one\n")
      commit(root, "first", "2020-01-01T00:00:00Z")
      write(root, "second.md", "two\n")
      commit(root, "second", "2020-06-01T00:00:00Z")
      val shallow: NioPath = NioFiles.createTempDirectory("site-publisher-git-shallow")
      try
        NioFiles.delete(shallow)
        git(root, "clone", "--no-local", "--depth", "1", root.toUri.toString, shallow.toString)
        val gitClone: Git = Git(shallow.toFile)
        try
          assert(gitClone.modificationDate(Path.fromHref("/first.md")).isEmpty)
          assert(gitClone.modificationDate(Path.fromHref("/second.md")).isEmpty)
        finally
          gitClone.close()
      finally
        delete(shallow)
  }

  private def withRepo(body: NioPath => Unit): Unit =
    val root: NioPath = NioFiles.createTempDirectory("site-publisher-git")
    try
      git(root, "init")
      git(root, "config", "user.email", "test@example.test")
      git(root, "config", "user.name", "Test")
      body(root)
    finally
      delete(root)

  private def write(root: NioPath, name: String, content: String): Unit =
    NioFiles.writeString(root.resolve(name), content, StandardCharsets.UTF_8)

  private def commit(root: NioPath, message: String, date: String): Unit =
    git(root, "add", ".")
    runGit(root, Seq("commit", "-m", message), Some(date))

  private def git(root: NioPath, args: String*): Unit =
    runGit(root, args, None)

  private def runGit(root: NioPath, args: Seq[String], dateEnv: Option[String]): Unit =
    val command: Seq[String] = "git" +: args
    val builder: ProcessBuilder = ProcessBuilder(command*).directory(root.toFile).redirectErrorStream(true)
    dateEnv.foreach: date =>
      builder.environment.put("GIT_AUTHOR_DATE", date)
      builder.environment.put("GIT_COMMITTER_DATE", date)
    val process: Process = builder.start()
    val output: String = String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    val status: Int = process.waitFor()
    assert(status == 0, s"${command.mkString(" ")} failed: $output")

  private def delete(path: NioPath): Unit =
    NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
