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

  // `File.listFiles` is not creation order. Fail unless `earlier` is actually ahead of `later`.
  private def requireListedBefore(dir: Path, earlier: String, later: String)(
    writeEarlierFirst: Boolean => Unit
  ): Unit =
    writeEarlierFirst(true)
    val firstTry: List[String] = org.podval.tools.publish.util.Files.list(dir.toFile).map(_.getName)
    val placed: Boolean =
      val earlierAt: Int = firstTry.indexOf(earlier)
      val laterAt: Int = firstTry.indexOf(later)
      earlierAt >= 0 && laterAt >= 0 && earlierAt < laterAt
    if !placed then writeEarlierFirst(false)
    val names: List[String] = org.podval.tools.publish.util.Files.list(dir.toFile).map(_.getName)
    assert(names.indexOf(earlier) >= 0 && names.indexOf(earlier) < names.indexOf(later), names)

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

  test("a directory reflows README.md") {
    withDir: dir =>
      val readme: Path = dir.resolve("README.md")
      Files.writeString(readme, "Hello world. Next.\n")
      assert(ProsePrettyPrint.run(Array(dir.toString)) == 0)
      assert(Files.readString(readme).contains("Hello world.\nNext."))
  }

  test("a directory reflows a file named in _site_ignore") {
    withDir: dir =>
      val malformed: String = "+++\ntitle\nHello.\n"
      requireListedBefore(dir, "_site_ignore", "skip.md"): ignoreFirst =>
        List("_site_ignore", "open.md", "skip.md", "keep.md").foreach(name => Files.deleteIfExists(dir.resolve(name)))
        if ignoreFirst then
          Files.writeString(dir.resolve("_site_ignore"), "skip.md\n")
          Files.writeString(dir.resolve("open.md"), malformed)
          Files.writeString(dir.resolve("skip.md"), "Hello world. Next.\n")
          Files.writeString(dir.resolve("keep.md"), "Hello world. Next.\n")
        else
          Files.writeString(dir.resolve("skip.md"), "Hello world. Next.\n")
          Files.writeString(dir.resolve("keep.md"), "Hello world. Next.\n")
          Files.writeString(dir.resolve("_site_ignore"), "skip.md\n")
          Files.writeString(dir.resolve("open.md"), malformed)
      val names: List[String] = org.podval.tools.publish.util.Files.list(dir.toFile).map(_.getName)
      assert(names.indexOf("_site_ignore") < names.indexOf("keep.md"), names)
      assert(ProsePrettyPrint.run(Array(dir.toString)) == 1)
      assert(Files.readString(dir.resolve("skip.md")).contains("Hello world.\nNext."))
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
      val names: List[String] = org.podval.tools.publish.util.Files.list(dir.toFile).map(_.getName)
      val otherAt: Int = names.indexOf("other.md")
      val skipAt: Int = List("note.md", "note.yml", "bad.md").map(names.indexOf).filter(_ >= 0).min
      assert(skipAt < otherAt, names)
      assert(ProsePrettyPrint.run(Array(dir.toString)) == 1)
      assert(Files.readString(note) == "Hello world. Next.\n")
      assert(Files.readString(other).contains("Hello world.\nNext."))
      assert(Files.readAllBytes(dir.resolve("note.yml")).sameElements(Array[Byte](0xff.toByte)))
      assert(Files.readAllBytes(bad).sameElements(Array[Byte](0xff.toByte)))
  }

  test("a directory reflows _drafts") {
    withDir: dir =>
      val drafts: Path = dir.resolve("_drafts")
      Files.createDirectories(drafts)
      val note: Path = drafts.resolve("note.md")
      Files.writeString(note, "Hello world. Next.\n")
      assert(ProsePrettyPrint.run(Array(dir.toString)) == 0)
      assert(Files.readString(note).contains("Hello world.\nNext."))
  }

  test("a directory reflows markdown and leaves xml bytes unchanged") {
    withDir: dir =>
      val xml: String =
        """<tei:TEI xmlns:tei="http://www.tei-c.org/ns/1.0"><tei:p>ok</tei:p></tei:TEI>
          |""".stripMargin
      requireListedBefore(dir, "note.xml", "note.md"): xmlFirst =>
        Files.deleteIfExists(dir.resolve("note.xml"))
        Files.deleteIfExists(dir.resolve("note.md"))
        if xmlFirst then
          Files.writeString(dir.resolve("note.xml"), xml)
          Files.writeString(dir.resolve("note.md"), "Hello world. Next.\n")
        else
          Files.writeString(dir.resolve("note.md"), "Hello world. Next.\n")
          Files.writeString(dir.resolve("note.xml"), xml)
      assert(ProsePrettyPrint.run(Array(dir.toString)) == 1)
      assert(Files.readString(dir.resolve("note.md")).contains("Hello world.\nNext."))
      assert(Files.readString(dir.resolve("note.xml")) == xml)
  }

  test("a directory skips an asset sidecar and still reflows a sibling") {
    withDir: dir =>
      requireListedBefore(dir, "note.md", "other.md"): noteFirst =>
        List("note.md", "note.yml", "other.md").foreach(name => Files.deleteIfExists(dir.resolve(name)))
        if noteFirst then
          Files.writeString(dir.resolve("note.md"), "Hello world. Next.\n")
          Files.writeString(dir.resolve("note.yml"), "asset: true\n")
          Files.writeString(dir.resolve("other.md"), "Hello world. Next.\n")
        else
          Files.writeString(dir.resolve("other.md"), "Hello world. Next.\n")
          Files.writeString(dir.resolve("note.md"), "Hello world. Next.\n")
          Files.writeString(dir.resolve("note.yml"), "asset: true\n")
      assert(ProsePrettyPrint.run(Array(dir.toString)) == 1)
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
        requireListedBefore(dir, "out", "inside.md"): outFirst =>
          List("out", "link.md", "inside.md").foreach(name => Files.deleteIfExists(dir.resolve(name)))
          if outFirst then
            Files.createSymbolicLink(dir.resolve("out"), outside)
            Files.createSymbolicLink(dir.resolve("link.md"), note)
            Files.writeString(dir.resolve("inside.md"), "Hello world. Next.\n")
          else
            Files.writeString(dir.resolve("inside.md"), "Hello world. Next.\n")
            Files.createSymbolicLink(dir.resolve("out"), outside)
            Files.createSymbolicLink(dir.resolve("link.md"), note)
        assert(ProsePrettyPrint.run(Array(dir.toString)) == 1)
        assert(Files.isSymbolicLink(dir.resolve("out")))
        assert(Files.isSymbolicLink(dir.resolve("link.md")))
        assert(Files.readString(note) == "Hello world. Next.\n")
        assert(Files.readString(other) == "Hello world. Next.\n")
        assert(Files.readString(dir.resolve("inside.md")).contains("Hello world.\nNext."))
    finally
      delete(outside)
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
  }
