package org.podval.tools.publish.site

import org.podval.tools.publish.markup.StoreFile
import org.podval.tools.publish.path.{Href, Path, PathMatch}
import org.podval.tools.publish.util.Files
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

  test("publicPath drops a directory index and keeps a dashed index file") {
    assert(Path("index").html.publicPath == "/")
    assert(Path("notes", "index").html.publicPath == "/notes/")
    assert(Path("book", "book", "index").html.publicPath == "/book/book/")
    assert(Path("archive-index").html.publicPath == "/archive-index.html")
    assert(Path("stores-index").html.publicPath == "/stores-index.html")
    assert(Path("notes").html.publicPath == "/notes.html")
    assert(Path("notes", "index").withExtension("xml").publicPath == "/notes/index.xml")
    assert(Path.root.publicPath == "/")
  }

  test("resolveAlias joins relative aliases from the parent directory") {
    val page: Path = Path("dir", "page").html
    assert(page.resolveAlias("sib").toString == "/dir/sib.html")
    assert(page.resolveAlias("sub/page").toString == "/dir/sub/page.html")
    val notes: Path = Path("notes").html
    assert(notes.resolveAlias("notes-alias").toString == "/notes-alias.html")
  }

  test("resolveAlias absolute aliases start at site root") {
    val page: Path = Path("dir", "page").html
    assert(page.resolveAlias("/other").toString == "/other.html")
    assert(page.resolveAlias("/a/b").toString == "/a/b.html")
  }

  test("resolveAlias drops . segments") {
    val page: Path = Path("dir", "page").html
    assert(page.resolveAlias("./sib").toString == "/dir/sib.html")
    assert(page.resolveAlias("/a/./b").toString == "/a/b.html")
  }

  test("resolveAlias resolves .. and clamps at site root") {
    val page: Path = Path("dir", "page").html
    assert(page.resolveAlias("../sib").toString == "/sib.html")
    assert(page.resolveAlias("../../outside").toString == "/outside.html")
    assert(page.resolveAlias("/a/b/../c").toString == "/a/c.html")
    val notes: Path = Path("notes").html
    assert(notes.resolveAlias("../other").toString == "/other.html")
    assert(notes.resolveAlias("../../escape").toString == "/escape.html")
  }

  test("resolveAlias keeps an authored html suffix") {
    val page: Path = Path("dir", "page").html
    assert(page.resolveAlias("/about.html").toString == "/about.html")
    assert(page.resolveAlias("/about.html/").toString == "/about.html")
    assert(page.resolveAlias("./sib.html").toString == "/dir/sib.html")
    assert(page.resolveAlias("about.md").toString == "/dir/about.html")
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

  test("fromHref keeps a last-dot suffix that is not a published file type") {
    val notes: Path = Path.fromHref("/Scala 3.5 notes")
    assert(notes.toString == "/Scala 3.5 notes")
    assert(notes.fileName == "Scala 3.5 notes")
    assert(notes.extension.isEmpty)
    val version: Path = Path.fromHref("/notes/v1.2b")
    assert(version.toString == "/notes/v1.2b")
    assert(version.fileName == "v1.2b")
    assert(version.extension.isEmpty)
    assert(Path.fromHref("/notes/v1.2b.html").fileName == "v1.2b")
    assert(Path.fromHref("/notes/v1.2b.html").extension.contains("html"))
    assert(Path.fromHref("/search.json").extension.contains("json"))
    assert(Path.fromHref("clip.mp4").extension.contains("mp4"))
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
    assert(Path("archive").resolveStoreFile("books.xml", Some("archive")).toString ==
      "/archive/books.xml")
    assert(Path("archive", "books").resolveStoreFile("derzhavin.xml", Some("book")).toString ==
      "/archive/books/book/derzhavin.xml")
    assert(Path("archive", "rgada").resolveStoreFile("VII.xml", Some("category")).toString ==
      "/archive/rgada/category/VII.xml")
    assert(Path("manual", "index").indexedDirectory == Seq("manual"))
    assert(Path("manual", "index").resolveStoreFile("about.md", None).toString == "/manual/about.md")
    assert(Path("stores").resolveStoreFile("zebra.md", Some("note")).toString ==
      "/stores/note/zebra.md")
    assert(Path("archive").resolveStoreFile("books.xml", None).toString == "/archive/books.xml")
    assert(Path("archive", "books").resolveStoreFile("255.2", Some("book")).toString ==
      "/archive/books/book/255.2")
  }

  test("selectorSegment drops only a repeated last segment") {
    assert(Path.selectorSegment(Some("book"), Seq("archive")) == Some("book"))
    assert(Path.selectorSegment(Some("archive"), Seq("archive")).isEmpty)
  }

  test("StoreFile.parse rejects empty, slash, and dot names") {
    Seq("", "a/b", ".", "..").foreach: name =>
      StoreFile.parse(name) match
        case Left(raw) => assert(raw == name)
        case Right(_) => fail(name)
  }

  test("StoreFile.parse accepts a dotted name") {
    Seq("col.v2", "file.1", "file.svg").foreach: name =>
      StoreFile.parse(name) match
        case Right(file) => assert(file.name == name)
        case Left(rejected) => fail(rejected)
  }

  test("nameAndExtension keeps a leading dot, an empty suffix, and digits in the name") {
    assert(Files.nameAndExtension(".svg") == (".svg", None))
    assert(Files.nameAndExtension(".well-known") == (".well-known", None))
    assert(Files.nameAndExtension("foo.") == ("foo.", None))
    assert(Files.nameAndExtension("255.2") == ("255.2", None))
    assert(Files.nameAndExtension("file.svg") == ("file", Some("svg")))
    assert(Files.nameAndExtension("a.b.c") == ("a.b", Some("c")))
    assert(Path.fromHref("/.svg").fileName == ".svg")
    assert(Path.fromHref("/.svg").extension.isEmpty)
    assert(Path.fromHref("/a/.svg").fileName == ".svg")
    assert(Path.fromHref("/a/.svg").extension.isEmpty)
    assert(Path.fromHref("foo.").fileName == "foo.")
    assert(Path.fromHref("foo.").extension.isEmpty)
  }

  test("relativeFile is html files and ./ ../, not wiki names") {
    assert(Href.parse("index.html").relativeFile)
    assert(Href.parse("./Alpha.html").relativeFile)
    assert(Href.parse("../index.html").relativeFile)
    assert(!Href.parse("notes").relativeFile)
    assert(!Href.parse("Nested Book").relativeFile)
    assert(!Href.parse("book/book").relativeFile)
    assert(!Href.parse("/book/book/index.html").relativeFile)
    assert(Href.parse("clip.mp4").findMode == PathMatch.Suffix)
    assert(Href.parse("/clip.mp4").findMode == PathMatch.Full)
  }

  test("Href.parse leaves %20 in a markdown file name") {
    val href: Href = Href.parse("Home%20Assistant.md")
    assert(href.extension.contains("md"))
    assert(href.name == "Home%20Assistant")
  }

  test("exclude prefixes keep dotted segments and strip only a markup extension") {
    def prefix(raw: String): ExcludePrefix = ExcludePrefix.parse("exclude", raw).toOption.get
    val topic: Path = Path(Seq("notes", "my.topic"), Some("md"))
    assert(ExcludePrefix.excludes(Seq(prefix("notes/my.topic")), topic))
    assert(ExcludePrefix.excludes(Seq(prefix("notes/my.topic.md")), topic))
    assert(ExcludePrefix.excludes(Seq(prefix("notes/my.topic.MD")), topic))
    assert(ExcludePrefix.excludes(Seq(prefix("notes/my.topic.markdown")), topic))
    assert(ExcludePrefix.excludes(Seq(prefix("/notes/my.topic")), topic))
    assert(ExcludePrefix.excludes(Seq(prefix(" notes//my.topic ")), topic))
    assert(!ExcludePrefix.excludes(Seq(prefix("notes/my")), topic))
    val dotted: Path = Path(Seq("dubnov", "255.2"))
    assert(ExcludePrefix.excludes(Seq(prefix("dubnov/255.2")), dotted))
    assert(!ExcludePrefix.excludes(Seq(prefix("dubnov/255")), dotted))
    val yml: Path = Path(Seq("dir", "foo"), Some("yml"))
    assert(!ExcludePrefix.excludes(Seq(prefix("dir/foo.yml")), yml))
    assert(ExcludePrefix.excludes(Seq(prefix("dir/foo")), yml))
    val literal: Path = Path(Seq("notes", "foo.yml"))
    assert(ExcludePrefix.excludes(Seq(prefix("notes/foo.yml")), literal))
    assert(!ExcludePrefix.excludes(Seq(prefix("notes/foo")), literal))
    assert(ExcludePrefix.excludes(Seq(prefix("notes/page.adoc")), Path(Seq("notes", "page"), Some("adoc"))))
    assert(ExcludePrefix.excludes(Seq(prefix("notes/page.asciidoc")), Path(Seq("notes", "page"))))
    assert(ExcludePrefix.excludes(Seq(prefix("notes/page.xml")), Path(Seq("notes", "page"), Some("xml"))))
    assert(ExcludePrefix.excludes(Seq(prefix("notes/page.html")), Path(Seq("notes", "page"), Some("html"))))
    val dot: Path = Path(Seq("notes", ".", "my.topic"))
    assert(ExcludePrefix.excludes(Seq(prefix("notes/./my.topic")), dot))
    assert(!ExcludePrefix.excludes(Seq(prefix("notes/my.topic")), dot))
    val parent: Path = Path(Seq("notes", "..", "my.topic"))
    assert(ExcludePrefix.excludes(Seq(prefix("notes/../my.topic")), parent))
    assert(!ExcludePrefix.excludes(Seq(prefix("my.topic")), parent))
  }
