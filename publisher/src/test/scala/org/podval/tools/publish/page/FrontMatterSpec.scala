package org.podval.tools.publish.page

import org.podval.tools.publish.markup.{CategoryTarget, FrontMatter, PageErrorKind}
import org.podval.tools.publish.prose.{AsciiDocProse, FrontMatterFence, MarkdownProse, PrettyPrint, ProseFailure,
  ProseOptions}
import org.podval.tools.publish.site.{Site, SiteOptions}
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}
import java.time.LocalDate

final class FrontMatterSpec extends AnyFunSuite:
  private given CanEqual[LocalDate, LocalDate] = CanEqual.derived

  private def parts(input: String): (Option[String], String) =
    FrontMatterFence.split(input) match
      case Right(split) => split
      case Left(failure) => fail(failure.reason)

  private def roundTrip(input: String): Unit =
    val parsed: FrontMatter = FrontMatter.parse(parts(input)._1).toOption.get
    val rendered: String = parsed.write
    val reparsed: FrontMatter = FrontMatter.parse(parts(rendered)._1).toOption.get
    val rerendered: String = reparsed.write
    assert(rendered == rerendered)

  private def parse(input: String): (FrontMatter, String) =
    val (frontMatterInput, content) = parts(input)
    (FrontMatter.parse(frontMatterInput).toOption.get, content)

  test("empty FrontMatter") {
    val (_, content) = parse(
      """---
        |---
        |# Hello
        |""".stripMargin
    )
    assert(content ==
      """
        |
        |# Hello
        |""".stripMargin
    )
  }

  test("non-empty FrontMatter") {
    val (_, content) = parse(
      """---
        |title: Hello
        |date: 2026-03-22
        |tags: [yaml, markdown, test]
        |---
        |# Hello
        |""".stripMargin
    )
    assert(content ==
      """
        |
        |
        |
        |
        |# Hello
        |""".stripMargin
    )
  }

  test("FrontMatter must be a mapping") {
    val message: String = FrontMatter.parse(parts(
      """---
        |[yaml, markdown, test]
        |---
        |# Hello
        |""".stripMargin
    )._1).left.toOption.get
    assert(message.contains("Expected mapping for record"))
  }

  test("round-trip without FrontMatter") {
    roundTrip("# Hello\n")
  }

  test("round-trip with FrontMatter") {
    roundTrip(
      """---
        |title: Hello
        |date: 2026-03-22
        |tags: [yaml, markdown, test]
        |xxx: true
        |---
        |# Hello
        |""".stripMargin
    )
  }

  test("FrontMatter keys") {
    val (frontMatter, _) = parse(
      """---
        |title: Hello
        |date: '2026-03-22T14:17:00.001-04:00'
        |tags: [yaml, markdown, test]
        |categories: [important]
        |xxx: true
        |---
        |# Hello
        |""".stripMargin
    )
    assert(frontMatter.title.contains("Hello"))
    assert(frontMatter.tags == List("yaml", "markdown", "test"))
    assert(frontMatter.categories == List(CategoryTarget.Ref("important", "important")))
    assert(frontMatter.date.map(_.localDate).contains(LocalDate.of(2026, 3, 22)))
    assert(frontMatter.bibliography.isEmpty)
    assert(frontMatter.csl.isEmpty)
    assert(!frontMatter.asset)
  }

  test("a blank category is dropped and a wiki scalar is stored whole") {
    val (frontMatter, _) = parse(
      """---
        |categories:
        |  - ""
        |  - "   "
        |  - "[[Books|library]]"
        |  - "[[]]"
        |---
        |body
        |""".stripMargin
    )
    assert(frontMatter.categories == List(
      CategoryTarget.Ref("[[Books|library]]", "Books"),
      CategoryTarget.Unparsed("[[]]")
    ))
    val again: FrontMatter = FrontMatter.parse(parts(frontMatter.write)._1).toOption.get
    assert(again.categories == frontMatter.categories)
  }

  test("asset flag") {
    val (frontMatter, _) = parse(
      """---
        |asset: true
        |---
        |body
        |""".stripMargin
    )
    assert(frontMatter.asset)
  }

  test("write omits default false and empty lists and keeps an extra key") {
    val parsed: FrontMatter = FrontMatter.parse(Some(
      """title: Hello
        |pdf: false
        |tags: []
        |xxx: true
        |""".stripMargin
    )).toOption.get
    val written: String = parsed.write
    assert(written.contains("title: Hello"), written)
    assert(written.contains("xxx:"), written)
    assert(!written.contains("pdf:"), written)
    assert(!written.contains("tags:"), written)
    assert(!written.contains("asset:"), written)
    val again: FrontMatter = FrontMatter.parse(Some(written.stripPrefix("---\n").stripSuffix("---\n"))).toOption.get
    assert(again.equals(parsed))
  }

  test("citation defaults to true, write omits true, and false round-trips") {
    val missing: FrontMatter = FrontMatter.parse(Some("title: Hello\n")).toOption.get
    assert(missing.citation)
    assert(!missing.write.contains("citation:"), missing.write)
    val optedOut: FrontMatter = FrontMatter.parse(Some("citation: false\n")).toOption.get
    assert(!optedOut.citation)
    val written: String = optedOut.write
    assert(written.contains("citation: false"), written)
    val again: FrontMatter = FrontMatter.parse(Some(written.stripPrefix("---\n").stripSuffix("---\n"))).toOption.get
    assert(!again.citation)
    assert(again.equals(optedOut))
  }

  test("modified_time: not-a-date fails the fence") {
    val message: String = FrontMatter.parse(Some(
      """title: Hello
        |modified_time: not-a-date
        |""".stripMargin
    )).left.toOption.get
    assert(message.contains("Not a date: not-a-date"), message)
  }

  test("a non-date modified_time stays stashed and does not reject the page") {
    val parsed: FrontMatter = FrontMatter.parse(Some(
      """title: Hello
        |modified_time:
        |  nested: true
        |xxx: 1
        |""".stripMargin
    )).toOption.get
    assert(parsed.title.contains("Hello"))
    assert(parsed.modifiedTime.isEmpty)
    assert(parsed.copy().equals(parsed))
    val written: String = parsed.write
    assert(written.contains("modified_time:"), written)
    assert(written.contains("xxx:"), written)
    assert(!written.contains("math:"), written)
  }

  test("modified_time reads a date and copy keeps it") {
    val parsed: FrontMatter = FrontMatter.parse(Some(
      "title: Hello\nmodified_time: 2010-01-28T14:24:00.004-05:00\n"
    )).toOption.get
    assert(parsed.modifiedTime.map(_.toString).contains("2010-01-28T14:24:00.004-05:00"))
    assert(parsed.write.contains("modified_time:"))
    assert(parsed.copy().equals(parsed))
  }

  test("two parses of the same extras are equal") {
    val text: String = "title: Hello\nxxx: true\n"
    val a: FrontMatter = FrontMatter.parse(Some(text)).toOption.get
    val b: FrontMatter = FrontMatter.parse(Some(text)).toOption.get
    assert(a.equals(b))
    assert(a.copy().equals(a))
  }

  test("withoutFence, split, and peel agree on toml, crlf, eof, and an unclosed yaml fence") {
    val options = ProseOptions()
    val closed: String = "+++\ntitle = \"T\"\n+++\nHi\n"
    val unclosed: String = "+++\ntitle\nHi\n"
    val crlf: String = "---\ntitle: T\n---\nHello.\r\n"
    val eof: String = "---\ntitle: T\n---"
    val openYaml: String = "---\ntitle: T\nHello\n"
    val rule: String = "---\nHello\n----\n"
    val toml: ProseFailure = ProseFailure.Malformed("toml-front-matter")
    val openToml: ProseFailure = ProseFailure.Malformed("unclosed-front-matter")

    def agree(raw: String, failure: ProseFailure): Unit =
      assert(FrontMatterFence.withoutFence(raw) == Left(failure))
      assert(FrontMatterFence.split(raw) == Left(failure))
      assert(PrettyPrint.peelFrontMatter(raw) == Left(failure))
      assert(MarkdownProse.format(raw, options) == Left(failure))
      assert(MarkdownProse.blockPreorder(raw) == Left(failure))
      assert(AsciiDocProse.format(raw, options) == Left(failure))
      assert(AsciiDocProse.structure(raw) == Left(failure))

    agree(closed, toml)
    agree(unclosed, openToml)
    agree(crlf, ProseFailure.Crlf)
    assert(FrontMatterFence.withoutFence(eof) == Right((eof, "")))
    assert(PrettyPrint.peelFrontMatter(eof) == Right((eof, "")))
    val interior: Option[String] = parts(eof)._1
    assert(FrontMatter.parse(interior).toOption.get.title.contains("T"))
    assert(FrontMatterFence.split(openYaml) == Right((None, openYaml)))
    assert(FrontMatterFence.withoutFence(openYaml) == Right(("", openYaml)))
    assert(PrettyPrint.peelFrontMatter(openYaml) == Right(("", openYaml)))
    assert(FrontMatterFence.split(rule) == Right((None, rule)))
    assert(FrontMatterFence.withoutFence("---\n---") == Right(("---\n---", "")))
  }

  test("page load records crlf and toml and keeps an unclosed yaml fence as body") {
    val config: String =
      """title: Fence
        |description: fence load
        |domain: fence.test
        |author: A
        |email: a@fence.test
        |""".stripMargin
    val dir: NioPath = NioFiles.createTempDirectory("front-matter-load")
    try
      def write(name: String, text: String): Unit =
        val path: NioPath = dir.resolve(name)
        Option(path.getParent).foreach(parent => NioFiles.createDirectories(parent))
        NioFiles.writeString(path, text)
      write("_site_config.yml", config)
      write("index.md", "Home.\n")
      write("toml.md", "+++\ntitle = \"T\"\n+++\nHello from toml.\n")
      write("open-toml.md", "+++\ntitle\nHello from open toml.\n")
      write("cr.md", "Hello from crlf.\r\n")
      write("open.md", "---\ntitle: Hidden\nVisible sentence stays.\n")
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.toFile.getAbsolutePath,
        targetDirectoryNameOpt = Some(File(dir.toFile, "_site").getAbsolutePath),
        treatErrorsAsWarnings = true,
        logLevel = Level.WARN
      ))
      site.pages.load()

      def markup(stem: String): MarkupPage =
        site.pages.pages.collectFirst:
          case page: MarkupPage if page.sourcePath.exists(_.fileName == stem) => page
        .getOrElse(fail(s"missing $stem"))

      def refused(stem: String, reason: String): Unit =
        val page: MarkupPage = markup(stem)
        assert(page.markupContent(sectionId = None, isTerminal = true).isEmpty)
        assert(page.content.get.frontMatter.title.isEmpty)
        assert(site.errorLog.recorded(
          page.sourcePath.get,
          PageErrorKind.MalformedFrontMatter,
          s"Malformed FrontMatter: $reason"
        ))

      refused("toml", "toml-front-matter")
      refused("open-toml", "unclosed-front-matter")
      refused("cr", "crlf")
      val open: MarkupPage = markup("open")
      assert(open.content.get.frontMatter.title.isEmpty)
      assert(open.markupContent(sectionId = None, isTerminal = true).exists(_.getText.contains("Visible sentence stays.")))
      assert(!site.errorLog.recorded(open.sourcePath.get, PageErrorKind.MalformedFrontMatter))
    finally
      if NioFiles.exists(dir) then
        NioFiles.walk(dir).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete)
  }
