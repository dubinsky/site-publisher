package org.podval.tools.publish.site

import org.podval.metadata.Language
import org.podval.tools.publish.path.{FileName, Path}
import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class CloudflareRewriteSpec extends AnyFunSuite:
  private val table: Seq[CollectionAliases.Entry] = Seq(
    new CollectionAliases.Entry(Seq("col"), Some(Seq("col")), Path("col").html)
  )

  private def plain(stem: String): FileName =
    val parsed: FileName = FileName(stem)
    assert(parsed.base == stem && parsed.language.isEmpty && parsed.readingOf.isEmpty)
    parsed

  private def translated(stem: String, base: String, language: Language): FileName =
    val parsed: FileName = FileName(stem)
    assert(parsed.base == base && parsed.language.contains(language) && parsed.readingOf.isEmpty)
    parsed

  private def reading(stem: String, of: FileName): FileName =
    val parsed: FileName = FileName(stem)
    assert(parsed.readingOf.contains(of) && parsed.base == of.base && parsed.language.isEmpty)
    parsed

  private val doc: FileName = plain("doc")
  private val docRu: FileName = translated("doc-ru", "doc", Language.Russian)

  private final case class Expect(
    pathname: String,
    path: String,
    fileName: String,
    extension: Option[String],
    stem: String,
    parsed: FileName,
    rewritten: Option[String]
  )

  private val cases: Seq[Expect] = Seq(
    Expect(
      "/col/doc-ru+reg/facsimile",
      "/col/doc-ru+reg/facsimile",
      "facsimile",
      None,
      "doc-ru+reg",
      reading("doc-ru+reg", docRu),
      Some("/col/doc/facsimile.html")
    ),
    Expect(
      "/col/facsimile/doc+reg",
      "/col/facsimile/doc+reg",
      "doc+reg",
      None,
      "doc+reg",
      reading("doc+reg", doc),
      Some("/col/doc/facsimile.html")
    ),
    Expect(
      "/col/255.2",
      "/col/255.2",
      "255.2",
      None,
      "255.2",
      plain("255.2"),
      Some("/col/255.2.html")
    ),
    Expect(
      "/col/re-eh/facsimile",
      "/col/re-eh/facsimile",
      "facsimile",
      None,
      "re-eh",
      plain("re-eh"),
      Some("/col/re-eh/facsimile.html")
    ),
    Expect(
      "/col/doc-xx/facsimile",
      "/col/doc-xx/facsimile",
      "facsimile",
      None,
      "doc-xx",
      plain("doc-xx"),
      Some("/col/doc-xx/facsimile.html")
    ),
    Expect("/.svg", "/.svg", ".svg", None, ".svg", plain(".svg"), None),
    Expect("/a/.svg", "/a/.svg", ".svg", None, ".svg", plain(".svg"), None),
    Expect(
      "/col/foo/../doc",
      "/col/foo/../doc",
      "doc",
      None,
      "doc",
      doc,
      Some("/col/doc.html")
    ),
    Expect("/col/./doc", "/col/./doc", "doc", None, "doc", doc, Some("/col/doc.html")),
    Expect("foo", "/foo", "foo", None, "foo", plain("foo"), None),
    Expect("foo.", "/foo.", "foo.", None, "foo.", plain("foo."), None),
    Expect(
      "/col/v1.2b",
      "/col/v1.2b",
      "v1.2b",
      None,
      "v1.2b",
      plain("v1.2b"),
      Some("/col/v1.2b.html")
    ),
    Expect(
      "/col/Scala 3.5 notes",
      "/col/Scala 3.5 notes",
      "Scala 3.5 notes",
      None,
      "Scala 3.5 notes",
      plain("Scala 3.5 notes"),
      Some("/col/Scala 3.5 notes.html")
    )
  )

  private def cloudflare(name: String): File =
    val candidates: Seq[File] = Seq(
      File(s"src/main/resources/org/podval/tools/publish/site/cloudflare/$name"),
      File(s"publisher/src/main/resources/org/podval/tools/publish/site/cloudflare/$name")
    )
    candidates.find(_.isFile).getOrElse(
      throw IllegalStateException(s"$name not found from ${new File(".").getAbsolutePath}")
    )

  test("language-codes.js matches WorkerTables.languageCodesJs") {
    val actual: Array[Byte] = NioFiles.readAllBytes(cloudflare("language-codes.js").toPath)
    val expected: Array[Byte] = WorkerTables.languageCodesJs.getBytes(StandardCharsets.UTF_8)
    assert(actual.sameElements(expected))
  }

  test("rewrite.js published extensions match Href.publishedExtensions") {
    val rewrite: String = Files.read(cloudflare("rewrite.js"))
    org.podval.tools.publish.path.Href.publishedExtensions.toSeq.sorted.foreach: extension =>
      assert(rewrite.contains(s"\"$extension\""), extension)
    assert(parsePathJson("/col/v1.2b") == """{"path":["col","v1.2b"],"extension":null}""")
    assert(parsePathJson("/search.json") == """{"path":["search"],"extension":"json"}""")
  }

  test("pathname cases match Scala and the worker") {
    val path: NioPath = NioFiles.createTempDirectory("cloudflare-rewrite")
    try
      val aliases: File = path.resolve(CollectionAliases.fileName).toFile
      Files.write(aliases, CollectionAliases.json(table))
      cases.foreach: expect =>
        val parsed: Path = Path.fromHref(expect.pathname)
        assert(parsed.toString == expect.path, expect.pathname)
        assert(parsed.fileName == expect.fileName, expect.pathname)
        assert(parsed.extension == expect.extension, expect.pathname)
        assert(FileName(expect.stem) == expect.parsed, expect.pathname)
        val rewritten: Option[String] =
          CollectionAliases.rewrite(parsed, table).map(_.toString)
        assert(rewritten == expect.rewritten, expect.pathname)
        val (workerRewrite: String, workerRedirect: String) = worker(aliases, expect.pathname)
        assert(workerRewrite == expect.rewritten.getOrElse(""), expect.pathname)
        val redirect: String = expect.rewritten.filter(_ != expect.pathname).getOrElse("")
        assert(workerRedirect == redirect, expect.pathname)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
  }

  private def worker(aliases: File, pathname: String): (String, String) =
    val script: String =
      """import { readFileSync } from "node:fs";
        |import { rewritePath, redirectTarget } from "./rewrite.js";
        |const aliases = JSON.parse(readFileSync(process.env.ALIASES, "utf8"));
        |const rewritten = rewritePath(process.env.PATHNAME, aliases);
        |const redirect = redirectTarget(process.env.PATHNAME, aliases);
        |process.stdout.write((rewritten == null ? "" : String(rewritten)) + "\n");
        |process.stdout.write(redirect == null ? "" : String(redirect));
        |""".stripMargin
    val builder: ProcessBuilder = new ProcessBuilder("node", "--input-type=module", "-e", script)
      .directory(cloudflare("rewrite.js").getParentFile)
      .redirectErrorStream(true)
    val env: java.util.Map[String, String] = builder.environment()
    env.put("ALIASES", aliases.getAbsolutePath)
    env.put("PATHNAME", pathname)
    val process: Process = builder.start()
    val output: String = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    val code: Int = process.waitFor()
    assert(code == 0, output)
    val lines: Array[String] = output.split("\n", 2)
    (lines.head, if lines.length > 1 then lines(1) else "")

  test("redirectTarget sends an index file to its directory and leaves that directory") {
    val table: Seq[CollectionAliases.Entry] = Seq(
      new CollectionAliases.Entry(Seq("name"), Some(Seq("name")), Path("name", "index").html),
      new CollectionAliases.Entry(
        Seq("niab57"),
        Some(Seq("archive", "niab", "case", "57")),
        Path("archive", "niab", "case", "57", "index").html
      ),
      new CollectionAliases.Entry(Seq("search"), None, Path("search").html),
      new CollectionAliases.Entry(Seq("flat"), None, Path("archive-index").html),
      new CollectionAliases.Entry(Seq("col"), Some(Seq("col")), Path("col", "index").html)
    )
    val path: NioPath = NioFiles.createTempDirectory("cloudflare-directory")
    try
      val aliases: File = path.resolve(CollectionAliases.fileName).toFile
      Files.write(aliases, CollectionAliases.json(table))
      val cases: Seq[(String, String, String)] = Seq(
        ("/name", "/name/index.html", "/name/"),
        ("/name/", "/name/index.html", ""),
        ("/name/index.html", "/name/index.html", "/name/"),
        ("/name/alter-rebbe", "/name/alter-rebbe.html", "/name/alter-rebbe.html"),
        ("/niab57", "/archive/niab/case/57/index.html", "/archive/niab/case/57/"),
        ("/niab57/", "/archive/niab/case/57/index.html", "/archive/niab/case/57/"),
        ("/search", "/search.html", "/search.html"),
        ("/search/", "/search.html", "/search.html"),
        ("/flat", "/archive-index.html", "/archive-index.html"),
        ("/col", "/col/index.html", "/col/"),
        ("/col/", "/col/index.html", ""),
        ("/col/index.html", "/col/index.html", "/col/"),
        ("/col/sub/index.html", "/col/sub/index.html", ""),
        ("/col/sub/", "/col/sub.html", "/col/sub.html"),
        ("/col/case/57/index.html", "/col/case/57/index.html", ""),
        ("/col/case/57/", "/col/case/57.html", "/col/case/57.html"),
        ("/col/doc/index.html", "/col/doc/index.html", "")
      )
      assert(CollectionAliases.canonicalPath(Path("name", "index").html, table).written == "/name/")
      assert(CollectionAliases.canonicalPath(Path("col", "index").html, table).written == "/col/")
      assert(CollectionAliases.canonicalPath(Path("col", "sub", "index").html, table).written == "/col/sub/index.html")
      assert(CollectionAliases.canonicalPath(Path("col", "case", "57", "index").html, table).written == "/col/case/57/index.html")
      assert(CollectionAliases.canonicalPath(Path("notes", "index").html, table).written == "/notes/")
      assert(
        CollectionAliases.canonicalPath(Path("archive", "niab", "case", "57", "index").html, table).written ==
          "/archive/niab/case/57/"
      )
      cases.foreach: (pathname, rewritten, redirect) =>
        val (workerRewrite: String, workerRedirect: String) = worker(aliases, pathname)
        assert(workerRewrite == rewritten, pathname)
        assert(workerRedirect == redirect, pathname)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
  }

  test("worker.js decodes the pathname once before redirectTarget") {
    val source: String = Files.read(cloudflare("worker.js"))
    val call: String = "decodedPathname(url.pathname)"
    assert(source.sliding(call.length).count(_ == call) == 1)
    assert(!source.contains("redirectTarget(url.pathname)"))
    assert(!source.contains("decodeURIComponent"))
    assert(source.contains("encodePath(target)"))
    val rewrite: String = Files.read(cloudflare("rewrite.js"))
    assert(rewrite.contains("export function decodedPathname"))
    assert(rewrite.contains("export function encodePath"))
  }

  test("encodePath matches UrlPath.encodePath") {
    val samples: Seq[String] = Seq(
      "/a b/c?d.html",
      "/notes/",
      "/",
      "/100%.html",
      "/a#b.html",
      "/\"<>\\`{}|^",
      "/\u0001\u007f",
      "/книги/a-b_c.d~e@f!$&'()*+,;=:"
    )
    samples.foreach: raw =>
      assert(encodePathJs(raw) == org.podval.tools.publish.path.UrlPath.encodePath(raw), raw)
  }

  test("worker redirect encodes a target segment that contains %") {
    val table: Seq[CollectionAliases.Entry] = Seq(
      new CollectionAliases.Entry(Seq("col"), Some(Seq("100%")), Path("100%").html)
    )
    val path: NioPath = NioFiles.createTempDirectory("cloudflare-encode-redirect")
    try
      val aliases: File = path.resolve(CollectionAliases.fileName).toFile
      Files.write(aliases, CollectionAliases.json(table))
      val location: String = workerLocation(aliases, "https://fixture.test/col/001")
      assert(location == "https://fixture.test/100%25/001.html", location)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
  }

  test("decodedPathname keeps %2F inside one segment") {
    val decoded: String = decodedPathnameJs("/col/foo%2Fbar")
    assert(decoded == "/col/foo%2Fbar", decoded)
    assert(parsePathJson(decoded) == """{"path":["col","foo%2Fbar"],"extension":null}""")
  }

  test("url.pathname decodes onto the raw alias prefix") {
    val cases: Seq[(String, String, String, String)] = Seq(
      ("what?", "what%3F", "/what?/001", "/archive/001.html"),
      ("cloud notes", "cloud%20notes", "/cloud notes/001", "/archive/001.html"),
      ("a#b", "a%23b", "/a#b/001", "/archive/001.html"),
      ("100%", "100%25", "/100%/001", "/archive/001.html"),
      ("100%5C", "100%255C", "/100%5C/001", "/archive/001.html"),
      ("книги", java.net.URLEncoder.encode("книги", StandardCharsets.UTF_8), "/книги/001", "/archive/001.html")
    )
    val path: NioPath = NioFiles.createTempDirectory("cloudflare-percent")
    try
      cases.foreach: (segment, encoded, decoded, rewritten) =>
        val table: Seq[CollectionAliases.Entry] = Seq(
          new CollectionAliases.Entry(Seq(segment), Some(Seq("archive")), Path("archive").html)
        )
        val aliases: File = path.resolve(CollectionAliases.fileName).toFile
        Files.write(aliases, CollectionAliases.json(table))
        val request: String = s"https://fixture.test/$encoded/001"
        val (gotDecoded: String, gotRewrite: String) = pathnameDecode(aliases, request)
        assert(gotDecoded == decoded, request)
        assert(gotRewrite == rewritten, request)
        val scalaRewrite: String =
          CollectionAliases.rewrite(Path.fromHref(decoded), table).map(_.toString).getOrElse("")
        assert(scalaRewrite == rewritten, decoded)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
  }

  test("a decoded non-ASCII alias matches CollectionAliases.rewrite") {
    val segment: String = "книги"
    val decoded: String = s"/$segment/001"
    val encoded: String =
      "/" + java.net.URLEncoder.encode(segment, StandardCharsets.UTF_8) + "/001"
    val table: Seq[CollectionAliases.Entry] = Seq(
      new CollectionAliases.Entry(Seq(segment), Some(Seq("books")), Path("books").html)
    )
    val path: NioPath = NioFiles.createTempDirectory("cloudflare-decode")
    try
      val aliases: File = path.resolve(CollectionAliases.fileName).toFile
      Files.write(aliases, CollectionAliases.json(table))
      val scalaRewrite: String =
        CollectionAliases.rewrite(Path.fromHref(decoded), table).map(_.toString).getOrElse("")
      assert(scalaRewrite == "/books/001.html")
      val (encodedRedirect: String, decodedRedirect: String) = redirectDecoded(aliases, encoded)
      assert(encodedRedirect == "")
      assert(decodedRedirect == scalaRewrite)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
  }

  test("255.٢ is one name in Scala and an extension in rewrite.js") {
    val arabic: String = "255.\u0662"
    val href: String = s"/col/$arabic"
    val parsed: Path = Path.fromHref(href)
    assert(parsed.path == Seq("col", arabic))
    assert(parsed.fileName == arabic)
    assert(parsed.extension.isEmpty)
    val dotted: Path = Path.fromHref("/col/255.2")
    assert(dotted.path == Seq("col", "255.2"))
    assert(dotted.extension.isEmpty)
    assert(parsePathJson("/col/255.2") == """{"path":["col","255.2"],"extension":null}""")
    assert(parsePathJson(href) == s"""{"path":["col","255"],"extension":"${"\u0662"}"}""")
  }

  private def pathnameDecode(aliases: File, request: String): (String, String) =
    val script: String =
      """import { readFileSync } from "node:fs";
        |import { decodedPathname, redirectTarget } from "./rewrite.js";
        |const aliases = JSON.parse(readFileSync(process.env.ALIASES, "utf8"));
        |const url = new URL(process.env.REQUEST);
        |const decoded = decodedPathname(url.pathname);
        |const target = redirectTarget(decoded, aliases);
        |process.stdout.write((decoded == null ? "" : String(decoded)) + "\n");
        |process.stdout.write(target == null ? "" : String(target));
        |""".stripMargin
    val lines: Array[String] = nodeScript(aliases, script, "REQUEST", request).split("\n", 2)
    (lines.head, if lines.length > 1 then lines(1) else "")

  private def redirectDecoded(aliases: File, encoded: String): (String, String) =
    val script: String =
      """import { readFileSync } from "node:fs";
        |import { redirectTarget } from "./rewrite.js";
        |const aliases = JSON.parse(readFileSync(process.env.ALIASES, "utf8"));
        |const encoded = process.env.ENCODED;
        |const raw = redirectTarget(encoded, aliases);
        |const decoded = redirectTarget(decodeURIComponent(encoded), aliases);
        |process.stdout.write((raw == null ? "" : String(raw)) + "\n");
        |process.stdout.write(decoded == null ? "" : String(decoded));
        |""".stripMargin
    val lines: Array[String] = nodeScript(aliases, script, "ENCODED", encoded).split("\n", 2)
    (lines.head, if lines.length > 1 then lines(1) else "")

  private def encodePathJs(path: String): String =
    val script: String =
      """import { encodePath } from "./rewrite.js";
        |process.stdout.write(encodePath(process.env.PATHNAME));
        |""".stripMargin
    nodeScript(cloudflare("rewrite.js"), script, "PATHNAME", path)

  private def decodedPathnameJs(pathname: String): String =
    val script: String =
      """import { decodedPathname } from "./rewrite.js";
        |const decoded = decodedPathname(process.env.PATHNAME);
        |process.stdout.write(decoded == null ? "" : String(decoded));
        |""".stripMargin
    nodeScript(cloudflare("rewrite.js"), script, "PATHNAME", pathname)

  private def workerLocation(aliases: File, request: String): String =
    // worker.js imports collection-aliases.json; drive the same steps here.
    val driven: String =
      """import { readFileSync } from "node:fs";
        |import { decodedPathname, encodePath, redirectTarget } from "./rewrite.js";
        |const aliases = JSON.parse(readFileSync(process.env.ALIASES, "utf8"));
        |const url = new URL(process.env.REQUEST);
        |const pathname = decodedPathname(url.pathname);
        |const target = redirectTarget(pathname, aliases);
        |if (target != null) url.pathname = encodePath(target);
        |process.stdout.write(url.toString());
        |""".stripMargin
    nodeScript(aliases, driven, "REQUEST", request)

  private def parsePathJson(pathname: String): String =
    val script: String =
      """import { parsePath } from "./rewrite.js";
        |process.stdout.write(JSON.stringify(parsePath(process.env.PATHNAME)));
        |""".stripMargin
    nodeScript(cloudflare("rewrite.js"), script, "PATHNAME", pathname)

  private def nodeScript(aliases: File, script: String, envName: String, envValue: String): String =
    val builder: ProcessBuilder = new ProcessBuilder("node", "--input-type=module", "-e", script)
      .directory(cloudflare("rewrite.js").getParentFile)
      .redirectErrorStream(true)
    val env: java.util.Map[String, String] = builder.environment()
    env.put("ALIASES", aliases.getAbsolutePath)
    env.put(envName, envValue)
    val process: Process = builder.start()
    val output: String = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    val code: Int = process.waitFor()
    assert(code == 0, output)
    output
