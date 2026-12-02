package org.podval.tools.publish.site

import org.scalatest.funsuite.AnyFunSuite

final class PathSpec extends AnyFunSuite:
  test("toString, html, withoutHtml, add") {
    val notes: Path = Path("notes").html
    assert(notes.toString == "/notes.html")
    assert(notes.fileName == "notes")
    assert(notes.withoutHtml.toString == "/notes")
    assert(notes.withoutHtml.withoutHtml.toString == "/notes")
    assert(Path("dir", "page").html.toString == "/dir/page.html")
    assert(Path("dir").add("page").toString == "/dir/page")
    assert(Path.root.toString == "/")
  }

  test("relativize joins relative aliases from the parent directory") {
    val page: Path = Path("dir", "page").html
    assert(page.relativize("sib").toString == "/dir/sib")
    assert(page.relativize("sub/page").toString == "/dir/sub/page")
    val notes: Path = Path("notes").html
    assert(notes.relativize("notes-alias").toString == "/notes-alias")
  }

  test("relativize absolute aliases start at site root") {
    val page: Path = Path("dir", "page").html
    assert(page.relativize("/other").toString == "/other")
    assert(page.relativize("/a/b").toString == "/a/b")
  }

  test("relativize drops . segments") {
    val page: Path = Path("dir", "page").html
    assert(page.relativize("./sib").toString == "/dir/sib")
    assert(page.relativize("/a/./b").toString == "/a/b")
  }

  test("relativize resolves .. and clamps at site root") {
    val page: Path = Path("dir", "page").html
    assert(page.relativize("../sib").toString == "/sib")
    assert(page.relativize("../../outside").toString == "/outside")
    assert(page.relativize("/a/b/../c").toString == "/a/c")
    val notes: Path = Path("notes").html
    assert(notes.relativize("../other").toString == "/other")
    assert(notes.relativize("../../escape").toString == "/escape")
  }

  test("fromHref keeps the last-segment extension") {
    val toc: Path = Path.fromHref("/book/book/index.html")
    assert(toc.toString == "/book/book/index.html")
    assert(toc.fileName == "index")
    assert(toc.extension.contains("html"))
    assert(Path.fromHref("index.html").toString == "/index.html")
    assert(Path.fromHref("/book/").toString == "/book")
    assert(Path.fromHref("/a/./b/../c.html").toString == "/a/./b/../c.html")
    assert(Path.fromHref("pixel.svg").toString == "/pixel.svg")
    assert(Path.fromHref("pixel.svg").extension.contains("svg"))
  }

  test("fromHref keeps dotted document ids as the file name") {
    val dotted: Path = Path.fromHref("/dubnov/255.2")
    assert(dotted.toString == "/dubnov/255.2")
    assert(dotted.fileName == "255.2")
    assert(dotted.extension.isEmpty)
    assert(Path.fromHref("090.1").toString == "/090.1")
    assert(Path.fromHref("/short/255.2.html").fileName == "255.2")
    assert(Path.fromHref("/short/255.2.html").extension.contains("html"))
  }

  test("resolveFrom joins relative html hrefs to the page directory") {
    val chunk: Path = Path("book", "book", "Alpha").html
    assert(chunk.resolveFrom("index.html").toString == "/book/book/index.html")
    assert(chunk.resolveFrom("./Beta.html").toString == "/book/book/Beta.html")
    assert(chunk.resolveFrom("../index.html").toString == "/book/index.html")
    assert(chunk.resolveFrom("/book/book/index.html").toString == "/book/book/index.html")
    assert(chunk.resolveFrom("/a/./b/../c.html").toString == "/a/c.html")
    val toc: Path = Path("chunked", "index").html
    assert(toc.resolveFrom("Alpha.html").toString == "/chunked/Alpha.html")
  }

  test("resolveFrom joins relative asset hrefs to the page directory") {
    val page: Path = Path("book", "notes").html
    assert(page.resolveFrom("pixel.svg").toString == "/book/pixel.svg")
    assert(page.resolveFrom("./pixel.svg").toString == "/book/pixel.svg")
    assert(page.resolveFrom("/pixel.svg").toString == "/pixel.svg")
    assert(page.resolveFrom("../pixel.svg").toString == "/pixel.svg")
    assert(page.resolveFrom("sample.pdf").toString == "/book/sample.pdf")
  }

  test("resolveStoreFile joins a file name under the selector") {
    assert(Path("archive").indexedDirectory == Seq("archive"))
    assert(Path("archive").resolveStoreFile("books.xml", Some("archive")).toString == "/archive/books.xml")
    assert(Path("archive", "books").resolveStoreFile("derzhavin.xml", Some("book")).toString ==
      "/archive/books/book/derzhavin.xml")
    assert(Path("archive", "rgada").resolveStoreFile("VII.xml", Some("category")).toString ==
      "/archive/rgada/category/VII.xml")
    assert(Path("manual", "index").indexedDirectory == Seq("manual"))
    assert(Path("manual", "index").resolveStoreFile("about.md", None).toString == "/manual/about.md")
    assert(Path("stores").resolveStoreFile("zebra.md", Some("note")).toString == "/stores/note/zebra.md")
    assert(Path("archive").resolveStoreFile("books.xml", Some("..")).toString == "/archive/books.xml")
    assert(Path("archive").resolveStoreFile("books.xml", Some("a/b")).toString == "/archive/books.xml")
    assert(Path("archive").resolveStoreFile("books.xml", Some("")).toString == "/archive/books.xml")
    assert(Path("archive").resolveStoreFile("books.xml", None).toString == "/archive/books.xml")
    assert(Path("archive", "books").resolveStoreFile("255.2", Some("book")).toString == "/archive/books/book/255.2")
  }

  test("isRelativeFileHref is html files and ./ ../, not wiki names") {
    assert(Path.isRelativeFileHref("index.html"))
    assert(Path.isRelativeFileHref("./Alpha.html"))
    assert(Path.isRelativeFileHref("../index.html"))
    assert(!Path.isRelativeFileHref("notes"))
    assert(!Path.isRelativeFileHref("Nested Book"))
    assert(!Path.isRelativeFileHref("book/book"))
    assert(!Path.isRelativeFileHref("/book/book/index.html"))
  }
