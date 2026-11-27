package org.podval.tools.publish.util

import org.scalatest.funsuite.AnyFunSuite
import java.io.File
import java.nio.file.{Files as NioFiles}

final class FilesSpec extends AnyFunSuite:
  private def temp(name: String): File = NioFiles.createTempDirectory(name).toFile

  private def deleteTree(root: File): Unit =
    NioFiles.walk(root.toPath).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))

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
