package org.podval.tools.publish.util

import org.scalatest.funsuite.AnyFunSuite
import java.io.{File, IOException}
import java.nio.file.{Files as NioFiles}
import java.nio.file.attribute.{PosixFilePermission, PosixFilePermissions}

final class FilesSpec extends AnyFunSuite:
  private def temp(name: String): File = NioFiles.createTempDirectory(name).toFile

  private def deleteTree(root: File): Unit =
    NioFiles.walk(root.toPath).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))

  test("list returns children sorted by name") {
    val root: File = temp("site-publisher-list")
    try
      Files.write(File(root, "zeta.md"), "z")
      Files.write(File(root, "alpha.md"), "a")
      Files.write(File(root, "mu.md"), "m")
      assert(Files.list(root).map(_.getName) == List("alpha.md", "mu.md", "zeta.md"))
    finally
      deleteTree(root)
  }

  test("replaceDirectory swaps a non-empty target and removes previous") {
    val root: File = temp("site-publisher-replace")
    try
      val target: File = File(root, "site")
      val staging: File = File(root, ".site.site-publisher-staging")
      val previous: File = File(root, ".site.site-publisher-previous")
      target.mkdirs()
      Files.write(File(target, "old.txt"), "old")
      staging.mkdirs()
      Files.write(File(staging, "new.txt"), "new")
      Files.replaceDirectory(staging, target, previous)
      assert(Files.read(File(target, "new.txt")) == "new")
      assert(!File(target, "old.txt").exists)
      assert(!previous.exists)
      assert(!staging.exists)
    finally
      deleteTree(root)
  }

  test("recover restores previous and does not promote staging") {
    val root: File = temp("site-publisher-recover-previous")
    try
      val target: File = File(root, "site")
      val staging: File = File(root, ".site.site-publisher-staging")
      val previous: File = File(root, ".site.site-publisher-previous")
      previous.mkdirs()
      Files.write(File(previous, "old.txt"), "old")
      staging.mkdirs()
      Files.write(File(staging, "partial.txt"), "partial")
      Files.recoverInterruptedSwap(target, previous, staging)
      assert(Files.read(File(target, "old.txt")) == "old")
      assert(!File(target, "partial.txt").exists)
      assert(!staging.exists)
      assert(!previous.exists)
    finally
      deleteTree(root)
  }

  test("recover drops previous when the target is already in place") {
    val root: File = temp("site-publisher-recover-both")
    try
      val target: File = File(root, "site")
      val staging: File = File(root, ".site.site-publisher-staging")
      val previous: File = File(root, ".site.site-publisher-previous")
      target.mkdirs()
      Files.write(File(target, "kept.txt"), "kept")
      previous.mkdirs()
      Files.write(File(previous, "old.txt"), "old")
      staging.mkdirs()
      Files.write(File(staging, "partial.txt"), "partial")
      Files.recoverInterruptedSwap(target, previous, staging)
      assert(Files.read(File(target, "kept.txt")) == "kept")
      assert(!File(target, "partial.txt").exists)
      assert(!previous.exists)
      assert(!staging.exists)
    finally
      deleteTree(root)
  }

  test("deleteDirectory throws when it cannot list a directory") {
    val root: File = temp("site-publisher-delete-list")
    try
      val directory: File = File(root, "locked")
      directory.mkdirs()
      val previous: java.util.Set[PosixFilePermission] =
        NioFiles.getPosixFilePermissions(directory.toPath)
      try
        val mode: String = "--x--x--x"
        NioFiles.setPosixFilePermissions(directory.toPath, PosixFilePermissions.fromString(mode))
        val readBack: String =
          PosixFilePermissions.toString(NioFiles.getPosixFilePermissions(directory.toPath))
        assume(
          System.getProperty("user.name") != "root" && readBack == mode,
          s"user.name=${System.getProperty("user.name")} mode=$readBack"
        )
        assert(directory.listFiles == null)
        val thrown: IOException = intercept[IOException](Files.deleteDirectory(directory))
        assert(thrown.getMessage.contains("Cannot list directory:"))
        assert(thrown.getMessage.contains(directory.getPath))
      finally
        NioFiles.setPosixFilePermissions(directory.toPath, previous)
    finally
      deleteTree(root)
  }

  test("deleteDirectory throws when it cannot delete a child") {
    val root: File = temp("site-publisher-delete-child")
    try
      val directory: File = File(root, "locked")
      directory.mkdirs()
      val child: File = File(directory, "child.txt")
      Files.write(child, "kept")
      val previous: java.util.Set[PosixFilePermission] =
        NioFiles.getPosixFilePermissions(directory.toPath)
      try
        val mode: String = "r-xr-xr-x"
        NioFiles.setPosixFilePermissions(directory.toPath, PosixFilePermissions.fromString(mode))
        val readBack: String =
          PosixFilePermissions.toString(NioFiles.getPosixFilePermissions(directory.toPath))
        assume(
          System.getProperty("user.name") != "root" && readBack == mode,
          s"user.name=${System.getProperty("user.name")} mode=$readBack"
        )
        val listed: Array[File] = directory.listFiles
        assert(listed != null && listed.exists(_.getPath == child.getPath))
        val thrown: IOException = intercept[IOException](Files.deleteDirectory(directory))
        assert(thrown.getMessage.contains(s"Cannot delete: ${child.getPath}"))
        assert(!thrown.getMessage.contains("Cannot list directory"))
      finally
        NioFiles.setPosixFilePermissions(directory.toPath, previous)
    finally
      deleteTree(root)
  }
