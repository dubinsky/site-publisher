package org.podval.tools.publish.prose

import org.scalatest.funsuite.AnyFunSuite
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

final class ProsePrettyPrintSpec extends AnyFunSuite:
  private def withDir(body: Path => Unit): Unit =
    val dir: Path = Files.createTempDirectory("prose-pretty")
    try body(dir)
    finally delete(dir)

  private def delete(dir: Path): Unit =
    if Files.exists(dir) then
      Files.walk(dir).sorted(java.util.Comparator.reverseOrder()).forEach(Files.delete)

  test("an unchanged file is not replaced") {
    withDir: dir =>
      val file: Path = dir.resolve("a.md")
      Files.writeString(file, "Hello.\n")
      val mtime = Files.getLastModifiedTime(file)
      assert(ProsePrettyPrint.run(Array(file.toString)) == 0)
      assert(Files.getLastModifiedTime(file).toMillis == mtime.toMillis)
      assert(!Files.exists(dir.resolve("a.md.pretty-print.tmp")))
  }

  test("bad utf-8 and crlf are not written") {
    withDir: dir =>
      val bad: Path = dir.resolve("bad.md")
      Files.write(bad, Array[Byte](0xff.toByte))
      assert(ProsePrettyPrint.run(Array(bad.toString)) == 1)
      assert(Files.readAllBytes(bad).sameElements(Array[Byte](0xff.toByte)))
      val crlf: Path = dir.resolve("cr.md")
      Files.write(crlf, "Hello.\r\n".getBytes(StandardCharsets.UTF_8))
      assert(ProsePrettyPrint.run(Array(crlf.toString)) == 1)
      assert(Files.readString(crlf) == "Hello.\r\n")
  }

  test("a memory path is refused") {
    withDir: dir =>
      val home: Path = dir.resolve("home")
      val file: Path = home.resolve(".grok").resolve("memory-v2").resolve("note.md")
      Files.createDirectories(file.getParent)
      Files.writeString(file, "Hello world. Next.\n")
      assert(ProsePrettyPrint.run(Array(file.toString), home) == 1)
      assert(Files.readString(file) == "Hello world. Next.\n")
  }

  test("a directory walk leaves README.md") {
    withDir: dir =>
      val readme: Path = dir.resolve("README.md")
      Files.writeString(readme, "Hello world. Next.\n")
      Files.writeString(dir.resolve("note.md"), "Hello world. Next.\n")
      assert(ProsePrettyPrint.run(Array(dir.toString)) == 0)
      assert(Files.readString(readme) == "Hello world. Next.\n")
      assert(Files.readString(dir.resolve("note.md")).contains("Hello world.\nNext."))
  }

  test("a directory walk honors _site_ignore") {
    withDir: dir =>
      val malformed: String = "+++\ntitle\nHello.\n"
      // `_site_ignore` sorts before the notes, so the walk sees it first.
      Files.writeString(dir.resolve("_site_ignore"), "skip.md\n")
      Files.writeString(dir.resolve("keep.md"), "Hello world. Next.\n")
      Files.writeString(dir.resolve("open.md"), malformed)
      Files.writeString(dir.resolve("skip.md"), "Hello world. Next.\n")
      assert(ProsePrettyPrint.run(Array(dir.toString)) == 1)
      assert(Files.readString(dir.resolve("skip.md")) == "Hello world. Next.\n")
      assert(Files.readString(dir.resolve("keep.md")).contains("Hello world.\nNext."))
      assert(Files.readString(dir.resolve("open.md")) == malformed)
  }

  test("a bad sidecar byte skips the prose file") {
    withDir: dir =>
      val note: Path = dir.resolve("note.md")
      Files.writeString(note, "Hello world. Next.\n")
      Files.write(dir.resolve("note.yml"), Array[Byte](0xff.toByte))
      val other: Path = dir.resolve("other.md")
      Files.writeString(other, "Hello world. Next.\n")
      val bad: Path = dir.resolve("bad.md")
      Files.write(bad, Array[Byte](0xff.toByte))
      // `bad.md` and `note.md` sort before `other.md`.
      assert(ProsePrettyPrint.run(Array(dir.toString)) == 1)
      assert(Files.readString(note) == "Hello world. Next.\n")
      assert(Files.readString(other).contains("Hello world.\nNext."))
      assert(Files.readAllBytes(dir.resolve("note.yml")).sameElements(Array[Byte](0xff.toByte)))
      assert(Files.readAllBytes(bad).sameElements(Array[Byte](0xff.toByte)))
  }

  test("a directory walk leaves _drafts") {
    withDir: dir =>
      val drafts: Path = dir.resolve("_drafts")
      Files.createDirectories(drafts)
      val note: Path = drafts.resolve("note.md")
      Files.writeString(note, "Hello world. Next.\n")
      Files.writeString(dir.resolve("keep.md"), "Hello world. Next.\n")
      assert(ProsePrettyPrint.run(Array(dir.toString)) == 0)
      assert(Files.readString(note) == "Hello world. Next.\n")
      assert(Files.readString(dir.resolve("keep.md")).contains("Hello world.\nNext."))
  }

  test("--include-drafts reflows _drafts in a directory walk") {
    withDir: dir =>
      val note: Path = dir.resolve("_drafts").resolve("note.md")
      Files.createDirectories(note.getParent)
      Files.writeString(note, "Hello world. Next.\n")
      Files.writeString(dir.resolve("keep.md"), "Hello world. Next.\n")
      assert(ProsePrettyPrint.run(Array("--include-drafts", dir.toString)) == 0)
      assert(Files.readString(note) == "Hello world.\nNext.\n")
      assert(Files.readString(dir.resolve("keep.md")) == "Hello world.\nNext.\n")
  }

  test("--include-drafts=false leaves _drafts and a bad value is refused") {
    withDir: dir =>
      val note: Path = dir.resolve("_drafts").resolve("note.md")
      Files.createDirectories(note.getParent)
      Files.writeString(note, "Hello world. Next.\n")
      assert(ProsePrettyPrint.run(Array("--include-drafts=false", dir.toString)) == 0)
      assert(Files.readString(note) == "Hello world. Next.\n")
      assert(ProsePrettyPrint.run(Array("--include-drafts=maybe", dir.toString)) == 2)
      assert(Files.readString(note) == "Hello world. Next.\n")
  }

  test("a directory reflows markdown and leaves xml bytes unchanged") {
    withDir: dir =>
      val xml: String =
        """<tei:TEI xmlns:tei="http://www.tei-c.org/ns/1.0"><tei:p>ok</tei:p></tei:TEI>
          |""".stripMargin
      // `note.xml` sorts before `page.md`, so a walk that stopped at the first skip would leave the page unwritten.
      Files.writeString(dir.resolve("note.xml"), xml)
      Files.writeString(dir.resolve("page.md"), "Hello world. Next.\n")
      assert(ProsePrettyPrint.run(Array(dir.toString)) == 0)
      assert(Files.readString(dir.resolve("page.md")).contains("Hello world.\nNext."))
      assert(Files.readString(dir.resolve("note.xml")) == xml)
  }

  test("a directory skips an asset sidecar and still reflows a sibling") {
    withDir: dir =>
      // `note.md` sorts before `other.md`.
      Files.writeString(dir.resolve("note.md"), "Hello world. Next.\n")
      Files.writeString(dir.resolve("note.yml"), "asset: true\n")
      Files.writeString(dir.resolve("other.md"), "Hello world. Next.\n")
      assert(ProsePrettyPrint.run(Array(dir.toString)) == 0)
      assert(Files.readString(dir.resolve("note.md")) == "Hello world. Next.\n")
      assert(Files.readString(dir.resolve("other.md")).contains("Hello world.\nNext."))
  }

  test("a directory does not follow a symlink out of the directory") {
    val outside: Path = Files.createTempDirectory("prose-pretty-outside")
    try
      val note: Path = outside.resolve("note.md")
      val other: Path = outside.resolve("other.md")
      Files.writeString(note, "Hello world. Next.\n")
      Files.writeString(other, "Hello world. Next.\n")
      withDir: dir =>
        // `a-out` and `a-link.md` sort before `inside.md`.
        Files.createSymbolicLink(dir.resolve("a-out"), outside)
        Files.createSymbolicLink(dir.resolve("a-link.md"), note)
        Files.writeString(dir.resolve("inside.md"), "Hello world. Next.\n")
        assert(ProsePrettyPrint.run(Array(dir.toString)) == 1)
        assert(Files.isSymbolicLink(dir.resolve("a-out")))
        assert(Files.isSymbolicLink(dir.resolve("a-link.md")))
        assert(Files.readString(note) == "Hello world. Next.\n")
        assert(Files.readString(other) == "Hello world. Next.\n")
        assert(Files.readString(dir.resolve("inside.md")).contains("Hello world.\nNext."))
    finally
      delete(outside)
  }

  test("a symlink stays a symlink and keeps its mode") {
    withDir: dir =>
      val target: Path = dir.resolve("note.md")
      val link: Path = dir.resolve("link.md")
      Files.writeString(target, "Hello world. Next.\n")
      val mode = Files.getPosixFilePermissions(target)
      Files.setPosixFilePermissions(target, java.nio.file.attribute.PosixFilePermissions.fromString("rw-r-----"))
      Files.createSymbolicLink(link, target.getFileName)
      assert(ProsePrettyPrint.run(Array(link.toString)) == 0)
      assert(Files.isSymbolicLink(link))
      assert(Files.readString(target).contains("Hello world.\nNext."))
      assert(
        Files.getPosixFilePermissions(target).equals(
          java.nio.file.attribute.PosixFilePermissions.fromString("rw-r-----")
        )
      )
      Files.setPosixFilePermissions(target, mode)
  }

  test("a named text file and an asset sidecar fail") {
    withDir: dir =>
      val text: Path = dir.resolve("a.txt")
      Files.writeString(text, "Hello.\n")
      assert(ProsePrettyPrint.run(Array(text.toString)) == 1)
      val note: Path = dir.resolve("note.md")
      Files.writeString(note, "Hello world. Next.\n")
      Files.writeString(dir.resolve("note.yml"), "asset: true\n")
      assert(ProsePrettyPrint.run(Array(note.toString)) == 1)
      assert(Files.readString(note) == "Hello world. Next.\n")
  }

  test("width flags") {
    withDir: dir =>
      val file: Path = dir.resolve("a.md")
      Files.writeString(file, "Hello world. Next.\n")
      assert(ProsePrettyPrint.run(Array("--width=0", file.toString)) == 0)
      assert(Files.readString(file) == "Hello world.\nNext.\n")
      Files.writeString(file, "Hello world. Next.\n")
      assert(ProsePrettyPrint.run(Array("--sentence-per-line=false", file.toString)) == 0)
      assert(Files.readString(file) == "Hello world. Next.\n")
      Files.writeString(file, "Hello world. Next.\n")
      assert(ProsePrettyPrint.run(Array("--width", file.toString)) == 2)
      assert(Files.readString(file) == "Hello world. Next.\n")
      assert(ProsePrettyPrint.run(Array("--width=-1", file.toString)) == 2)
      assert(Files.readString(file) == "Hello world. Next.\n")
      assert(ProsePrettyPrint.run(Array("--width=9999999999", file.toString)) == 2)
      assert(Files.readString(file) == "Hello world. Next.\n")
      assert(ProsePrettyPrint.run(Array("--serv", file.toString)) == 2)
      assert(Files.readString(file) == "Hello world. Next.\n")
  }
