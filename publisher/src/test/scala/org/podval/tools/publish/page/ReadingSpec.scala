package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.path.{FileName, Path}
import org.podval.tools.publish.site.{CollectionAliases, Site, SiteOptions}
import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class ReadingSpec extends AnyFunSuite:
  test("splitLang does not treat +reg as a language") {
    val doc: FileName = FileName("doc")
    assert(doc.base == "doc" && doc.language.isEmpty && doc.readingOf.isEmpty)

    val docRu: FileName = FileName("doc-ru")
    assert(docRu.base == "doc")
    assert(docRu.language.contains(Language.Russian))
    assert(docRu.readingOf.isEmpty)

    val reg: FileName = FileName("doc+reg")
    assert(reg.readingOf.contains(doc))
    assert(reg.base == "doc" && reg.language.isEmpty)
    assert(reg.transcribed == doc)

    val he: FileName = FileName("doc-he")
    assert(he.base == "doc" && he.language.contains(Language.Hebrew))
    val en: FileName = FileName("doc-en")
    assert(en.base == "doc" && en.language.contains(Language.English))

    val ruReg: FileName = FileName("doc-ru+reg")
    assert(ruReg.readingOf.contains(docRu))
    assert(ruReg.base == "doc" && ruReg.lang.isEmpty)
    assert(ruReg.transcribed == docRu)
    assert(ruReg.transcribed.stem == "doc-ru")
    assert(ruReg.transcribed.lang.contains(Language.Russian))

    val dated: FileName = FileName("2020-10-23-en")
    assert(dated.base == "2020-10-23")
    assert(dated.language.contains(Language.English) && dated.readingOf.isEmpty)

    List(
      "2020-10-23",
      "re-eh",
      "tisha-b-av",
      "internet-of-things-in-scala-on",
      "doc-eh",
      "doc-RU",
      "doc-uk",
      "nine-days",
      "ki-seitzei",
      "vo-eschanan",
      "2020-10-23-slug"
    ).foreach: name =>
      val parsed: FileName = FileName(name)
      assert(parsed.base == name && parsed.language.isEmpty && parsed.readingOf.isEmpty, name)
  }

  test("fileBase matches FileName.base") {
    val stems: Seq[String] = Seq(
      "doc+reg",
      "doc-ru",
      "doc-he",
      "doc-en",
      "doc-ru+reg",
      "doc+reg+reg",
      "2020-10-23-en",
      "2020-10-23",
      "re-eh",
      "tisha-b-av",
      "internet-of-things-in-scala-on",
      "doc-eh",
      "doc-RU",
      "doc-uk",
      "nine-days",
      "ki-seitzei",
      "vo-eschanan",
      "2020-10-23-slug"
    )
    val script: String =
      """import { fileBase } from "./rewrite.js";
        |const stems = process.env.STEMS.split("\n");
        |process.stdout.write(stems.map((stem) => fileBase(stem)).join("\n"));
        |""".stripMargin
    val builder: ProcessBuilder = new ProcessBuilder("node", "--input-type=module", "-e", script)
      .directory(rewriteJs.getParentFile)
      .redirectErrorStream(true)
    builder.environment().put("STEMS", stems.mkString("\n"))
    val process: Process = builder.start()
    val output: String = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    val code: Int = process.waitFor()
    assert(code == 0, output)
    val bases: Seq[String] = output.split("\n", -1).toSeq
    assert(bases.length == stems.length, output)
    stems.zip(bases).foreach: (stem, base) =>
      assert(base == FileName(stem).base, stem)
  }

  private def tei(
    body: String,
    lang: Option[String] = Some("ru"),
    bareLang: Option[String] = None,
    pb: Boolean = false
  ): String =
    val xmlLang: String = lang.fold("")(code => s""" xml:lang="$code"""")
    val langAttr: String = bareLang.fold("")(code => s""" lang="$code"""")
    val break: String = if pb then """<pb n="000-1"/>""" else ""
    s"""<TEI>
       |  <teiHeader>
       |    <fileDesc><titleStmt><title>t</title></titleStmt></fileDesc>
       |  </teiHeader>
       |  <text$xmlLang$langAttr><body>$break<p>$body</p></body></text>
       |</TEI>
       |""".stripMargin

  private val files: Map[String, String] = Map(
    "_site_config.yml" ->
      """title: Reading Fixture
        |description: regularized reading
        |domain: reading.test
        |author: Test
        |email: test@reading.test
        |lang: ru
        |facsimiles-url: https://facsimiles.test/
        |search:
        |  enabled: true
        |""".stripMargin,
    "index.md" -> "Home.\n",
    "col.xml" ->
      """<collection n="1" alias="col">
        |  <title>Case</title>
        |</collection>
        |""".stripMargin,
    "col/a.xml" -> tei("before"),
    "col/doc.xml" -> tei("diplomaticword", lang = Some("he"), pb = true),
    "col/doc+reg.xml" -> tei("regularizedword", lang = Some("he"), pb = true),
    "col/doc-ru.xml" -> tei("rudiplomatic", lang = Some("ru"), pb = true),
    "col/doc-ru+reg.xml" -> tei("ruregularized", lang = Some("ru"), pb = true),
    "col/z.xml" -> tei("after"),
    "same.xml" -> tei("sameoriginal", lang = Some("ru")),
    "same+reg.xml" -> tei("samereading", lang = Some("ru")),
    "name.xml" -> tei("nameoriginal", lang = Some("Russian")),
    "name+reg.xml" -> tei("namereading", lang = Some("ru")),
    "plain.xml" -> tei("plainoriginal", lang = None),
    "plain+reg.xml" -> tei("plainreading", lang = None),
    "bad.xml" -> tei("badoriginal", lang = Some("ru")),
    "bad+reg.xml" -> tei("badreading", lang = Some("he")),
    "gone+reg.xml" -> tei("gone reading", lang = Some("ru")),
    "clash.xml" -> tei("clashoriginal", lang = Some("ru")),
    "clash+reg.xml" -> tei("clashreading", lang = Some("he"), bareLang = Some("ru")),
    "inc.xml" ->
      """<collection n="2">
        |  <title>Included</title>
        |  <file>kept.xml</file>
        |</collection>
        |""".stripMargin,
    "inc/kept.xml" -> tei("keptoriginal"),
    "inc/kept+reg.xml" -> tei("keptreading"),
    "notes/a.md" -> "before note\n",
    "notes/m.md" -> "noteoriginal\n",
    "notes/m+reg.md" -> "noteregularized\n",
    "notes/z.md" -> "after note\n",
    "_terms.xml" ->
      """<?xml version="1.0" encoding="UTF-8"?>
        |<Terms>
        |  <term id="archive" selector="yes">
        |    <name lang="en" n="archive" plural="archives"/>
        |    <name lang="ru" n="архив" plural="архивы"/>
        |  </term>
        |</Terms>
        |""".stripMargin,
    "archive.xml" ->
      """<store>
        |  <by selector="archive">
        |    <file>case.xml</file>
        |  </by>
        |</store>
        |""".stripMargin,
    "archive/case.xml" ->
      """<collection n="3">
        |  <title>Year case</title>
        |</collection>
        |""".stripMargin,
    "archive/case/leaf.xml" -> tei("yeardiplomatic"),
    "archive/case/leaf+reg.xml" -> tei("yearregularized")
  )

  private def withSite(body: (Site, File) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-reading")
    try
      val dir: File = path.toFile
      files.foreach: (relative, content) =>
        Files.write(File(dir, relative), content)
      val target: File = File(dir, "_site")
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(target.getAbsolutePath),
        treatErrorsAsWarnings = true,
        logLevel = Level.WARN
      ))
      site.generate()
      body(site, target)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))

  private def html(target: File, relative: String): String =
    val file: File = File(target, relative)
    assert(file.isFile, s"missing $relative under $target")
    Files.read(file).replaceAll("\\s+", " ").replace("= ", "=")

  private def raw(target: File, relative: String): String =
    val file: File = File(target, relative)
    assert(file.isFile, s"missing $relative under $target")
    Files.read(file)

  private def bySource(site: Site, source: String): MarkupPage =
    val found: Option[Page] = site.pages.pages.find(_.sourcePath.exists(_.toString == source))
    assert(found.isDefined, s"missing page $source")
    found.get.asInstanceOf[MarkupPage]

  private def rewriteJs: File =
    val candidates: Seq[File] = Seq(
      File("src/main/resources/org/podval/tools/publish/site/cloudflare/rewrite.js"),
      File("publisher/src/main/resources/org/podval/tools/publish/site/cloudflare/rewrite.js")
    )
    candidates.find(_.isFile).getOrElse(
      throw IllegalStateException(s"rewrite.js not found from ${new File(".").getAbsolutePath}")
    )

  private def workerRewrite(aliases: File, pathname: String): String =
    nodeExport("rewritePath", aliases, pathname)

  private def workerRedirect(aliases: File, pathname: String): String =
    nodeExport("redirectTarget", aliases, pathname)

  private def nodeExport(fn: String, aliases: File, pathname: String): String =
    val script: String =
      s"""import { readFileSync } from "node:fs";
         |import { $fn } from "./rewrite.js";
         |const aliases = JSON.parse(readFileSync(process.env.ALIASES, "utf8"));
         |const out = $fn(process.env.PATHNAME, aliases);
         |process.stdout.write(out == null ? "" : String(out));
         |""".stripMargin
    val builder: ProcessBuilder = new ProcessBuilder("node", "--input-type=module", "-e", script)
      .directory(rewriteJs.getParentFile)
      .redirectErrorStream(true)
    val env: java.util.Map[String, String] = builder.environment()
    env.put("ALIASES", aliases.getAbsolutePath)
    env.put("PATHNAME", pathname)
    val process: Process = builder.start()
    val output: String = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    val code: Int = process.waitFor()
    assert(code == 0, output)
    output

  test("a +reg file is a regularized reading of the sibling, not a language") {
    withSite: (site, target) =>
      val index: String = html(target, "col/index.html")
      assert(index.contains("""href="/col/doc.html""""), index)
      assert(!index.contains("+reg"), index)

      val doc: MarkupPage = bySource(site, "/col/doc.xml")
      val reading: MarkupPage = bySource(site, "/col/doc+reg.xml")
      val translation: MarkupPage = bySource(site, "/col/doc-ru.xml")
      val translationReading: MarkupPage = bySource(site, "/col/doc-ru+reg.xml")
      val before: MarkupPage = bySource(site, "/col/a.xml")
      val after: MarkupPage = bySource(site, "/col/z.xml")
      assert(doc.prev.contains(before), doc.prev)
      assert(doc.next.contains(after), doc.next)
      assert(reading.prev.contains(before), reading.prev)
      assert(reading.next.contains(after), reading.next)
      assert(translation.prev.contains(before), translation.prev)
      assert(translation.next.contains(after), translation.next)
      assert(translationReading.prev.contains(before), translationReading.prev)
      assert(translationReading.next.contains(after), translationReading.next)
      assert(before.next.contains(doc), before.next)
      assert(!before.next.contains(reading), before.next)
      assert(after.prev.contains(doc), after.prev)

      val note: MarkupPage = bySource(site, "/notes/m.md")
      val noteReading: MarkupPage = bySource(site, "/notes/m+reg.md")
      val noteBefore: MarkupPage = bySource(site, "/notes/a.md")
      val noteAfter: MarkupPage = bySource(site, "/notes/z.md")
      assert(note.prev.contains(noteBefore), note.prev)
      assert(note.next.contains(noteAfter), note.next)
      assert(noteReading.prev.contains(noteBefore), noteReading.prev)
      assert(noteReading.next.contains(noteAfter), noteReading.next)
      assert(noteBefore.next.contains(note), noteBefore.next)
      val listing: String = html(target, "notes/index.html")
      assert(listing.contains("""href="/notes/m+reg.html""""), listing)

      val originalHtml: String = html(target, "col/doc.html")
      val readingHtml: String = html(target, "col/doc+reg.html")
      val translationHtml: String = html(target, "col/doc-ru.html")
      val translationReadingHtml: String = html(target, "col/doc-ru+reg.html")
      val regAt: Int = originalHtml.indexOf("""class="nav-item reading"""")
      val langAt: Int = originalHtml.indexOf("""class="nav-item translation"""")
      assert(langAt >= 0 && regAt > langAt, originalHtml)
      val regLink: String = originalHtml.substring(regAt, regAt + 160)
      assert(regLink.contains("""href="/col/doc+reg.html""""), regLink)
      assert(regLink.contains("[рег]"), regLink)
      assert(!regLink.contains("hreflang"), regLink)
      assert(!regLink.contains("lang="), regLink)
      assert(!readingHtml.contains("""class="nav-item reading""""), readingHtml)
      assert(!readingHtml.contains("""class="nav-item translation""""), readingHtml)
      assert(!readingHtml.contains("[рег]"), readingHtml)
      assert(!readingHtml.contains("[reg]"), readingHtml)
      val translationReg: Int = translationHtml.indexOf("""class="nav-item reading"""")
      assert(translationReg > translationHtml.indexOf("""class="nav-item translation""""), translationHtml)
      assert(translationHtml.substring(translationReg, translationReg + 180).contains("/col/doc-ru+reg.html"), translationHtml)
      assert(!translationReadingHtml.contains("""class="nav-item reading""""), translationReadingHtml)
      assert(!translationReadingHtml.contains("""class="nav-item translation""""), translationReadingHtml)

      val head: String = originalHtml.substring(0, originalHtml.indexOf("</head>"))
      assert(head.contains("hreflang"), head)
      assert(!head.contains("+reg"), head)
      assert(!readingHtml.substring(0, readingHtml.indexOf("</head>")).contains("hreflang"), readingHtml)
      assert(!translationReadingHtml.contains("hreflang"), translationReadingHtml)

      assert(File(target, "col/doc/facsimile.html").isFile)
      assert(!File(target, "col/doc+reg/facsimile.html").isFile)
      assert(!File(target, "col/doc-ru/facsimile.html").isFile)
      assert(!File(target, "col/doc-ru+reg/facsimile.html").isFile)
      assert(originalHtml.contains("""href="/col/doc/facsimile.html""""), originalHtml)
      assert(readingHtml.contains("""href="/col/doc/facsimile.html""""), readingHtml)
      assert(translationReadingHtml.contains("""href="/col/doc/facsimile.html""""), translationReadingHtml)
      val table: Seq[CollectionAliases.Entry] = CollectionAliases.entries(site.pages)
      assert(
        CollectionAliases.rewrite(Path.fromHref("/col/doc+reg/facsimile"), table).exists(_.toString == "/col/doc/facsimile.html")
      )
      assert(
        CollectionAliases.rewrite(Path.fromHref("/col/doc-ru+reg/facsimile"), table).exists(_.toString == "/col/doc/facsimile.html")
      )
      assert(
        site.pages.rewriteRequest(Path.fromHref("/col/doc+reg/facsimile")).exists(_.toString == "/col/doc/facsimile.html")
      )
      val aliases: File = File(target, CollectionAliases.fileName)
      assert(workerRewrite(aliases, "/col/doc+reg/facsimile") == "/col/doc/facsimile.html")
      assert(workerRewrite(aliases, "/col/facsimile/doc+reg") == "/col/doc/facsimile.html")
      assert(workerRewrite(aliases, "/col/doc-ru+reg/facsimile") == "/col/doc/facsimile.html")
      assert(workerRedirect(aliases, "/col/doc+reg/facsimile") == "/col/doc/facsimile.html")
      assert(workerRedirect(aliases, "/col/facsimile/doc+reg") == "/col/doc/facsimile.html")
      assert(workerRedirect(aliases, "/col/doc-ru+reg/facsimile") == "/col/doc/facsimile.html")
      assert(workerRedirect(aliases, "/col/doc/facsimile.html") == "")

      val errors: String = raw(target, "errors.html")
      assert(errors.contains("Wrong language in bad+reg.xml: he != ru"), errors)
      assert(errors.contains("no original for gone+reg.xml"), errors)
      assert(errors.contains("Wrong language in clash+reg:"), errors)
      assert(!errors.contains("Wrong language in clash+reg.xml"), errors)
      assert(!errors.contains("Wrong language in doc+reg"), errors)
      assert(!errors.contains("Wrong language in same+reg"), errors)
      assert(!errors.contains("Wrong language in name+reg"), errors)
      assert(!errors.contains("Wrong language in plain+reg"), errors)
      assert(!errors.contains("no original for doc+reg"), errors)
      assert(!errors.contains("no original for plain+reg"), errors)
      assert(!errors.contains("kept+reg"), errors)

      assert(File(target, "inc/kept+reg.html").isFile)
      val included: String = html(target, "inc/index.html")
      assert(included.contains("""href="/inc/kept.html""""), included)
      assert(!included.contains("+reg"), included)

      val years: String = html(target, "archive-years.html")
      assert(years.contains("""href="/archive/case/leaf.html""""), years)
      assert(!years.contains("leaf+reg"), years)

      val json: String = raw(target, "search.json")
      assert(json.contains("diplomaticword"), json)
      assert(json.contains("rudiplomatic"), json)
      assert(json.contains("noteoriginal"), json)
      assert(!json.contains("regularizedword"), json)
      assert(!json.contains("ruregularized"), json)
      assert(!json.contains("noteregularized"), json)
      assert(!json.contains("yearregularized"), json)
      assert(!json.contains("/col/doc+reg.html"), json)
  }

  test("worker facsimile keeps doc-ru on the original and does not collapse re-eh") {
    val leaf: String => String = lang =>
      s"""<TEI>
         |  <teiHeader><fileDesc><titleStmt><title>t</title></titleStmt></fileDesc></teiHeader>
         |  <text xml:lang="$lang"><body><pb n="1"/><p>leaf</p></body></text>
         |</TEI>
         |""".stripMargin
    withSources(Map(
      "_site_config.yml" ->
        """title: Suffix Fixture
          |description: known language codes
          |domain: suffix.test
          |author: Test
          |email: test@suffix.test
          |facsimiles-url: https://facsimiles.test/
          |""".stripMargin,
      "index.md" -> "Home.\n",
      "col.xml" ->
        """<collection n="1" alias="col">
          |  <title>Case</title>
          |</collection>
          |""".stripMargin,
      "col/doc.xml" -> leaf("he"),
      "col/doc-ru.xml" -> leaf("ru")
    )): (site, target) =>
      assert(File(target, "col/doc/facsimile.html").isFile)
      assert(!File(target, "col/doc-ru/facsimile.html").isFile)
      val table: Seq[CollectionAliases.Entry] = CollectionAliases.entries(site.pages)
      assert(
        CollectionAliases.rewrite(Path.fromHref("/col/doc-ru/facsimile"), table)
          .exists(_.toString == "/col/doc/facsimile.html")
      )
      assert(
        CollectionAliases.rewrite(Path.fromHref("/col/re-eh/facsimile"), table)
          .exists(_.toString == "/col/re-eh/facsimile.html")
      )
      val aliases: File = File(target, CollectionAliases.fileName)
      assert(workerRewrite(aliases, "/col/doc-ru/facsimile") == "/col/doc/facsimile.html")
      assert(workerRewrite(aliases, "/col/re-eh/facsimile") == "/col/re-eh/facsimile.html")
  }

  test("daily-note and re-eh html lang are en; confirmation the hunt did not run") {
    withSources(Map(
      "_site_config.yml" ->
        """title: Suffix Fixture
          |description: omitted site lang
          |domain: suffix.test
          |author: Test
          |email: test@suffix.test
          |""".stripMargin,
      "index.md" -> "Home.\n",
      "days/2020-10-23.md" -> "A day.\n",
      "re-eh.adoc" -> "A parsha.\n"
    )): (_, target) =>
      def htmlLang(page: String): String =
        val at: Int = page.indexOf("<html")
        assert(at >= 0, page)
        page.substring(at, page.indexOf(">", at) + 1)
      val day: String = htmlLang(html(target, "days/2020-10-23.html"))
      assert(day.contains("""lang="en""""), day)
      assert(!day.contains("""lang="23""""), day)
      val parsha: String = htmlLang(html(target, "re-eh.html"))
      assert(parsha.contains("""lang="en""""), parsha)
      assert(!parsha.contains("""lang="eh""""), parsha)
  }

  test("prev/next outside a collection skip translations and keep a non-code stem") {
    withSources(Map(
      "_site_config.yml" ->
        """title: Neighbors Fixture
          |description: prev and next
          |domain: neighbors.test
          |author: Test
          |email: test@neighbors.test
          |lang: ru
          |""".stripMargin,
      "index.md" -> "Home.\n",
      "notes/about.md" -> "A note.\n",
      "notes/about-en.md" -> "A note in English.\n",
      "notes/plain.md" -> "No other reading.\n",
      "notes/re-eh.md" -> "Not a language.\n"
    )): (site, target) =>
      val about: MarkupPage = bySource(site, "/notes/about.md")
      val aboutEn: MarkupPage = bySource(site, "/notes/about-en.md")
      val plain: MarkupPage = bySource(site, "/notes/plain.md")
      val reEh: MarkupPage = bySource(site, "/notes/re-eh.md")
      assert(!about.next.contains(aboutEn), about.next)
      assert(aboutEn.prev == about.prev, aboutEn.prev)
      assert(aboutEn.next == about.next, aboutEn.next)
      assert(plain.prev.contains(about), plain.prev)
      assert(!plain.prev.contains(aboutEn), plain.prev)
      assert(plain.next.contains(reEh), plain.next)
      val listing: String = html(target, "notes/index.html")
      assert(listing.contains("""href="/notes/about-en.html""""), listing)
      assert(listing.contains("""href="/notes/re-eh.html""""), listing)
  }

  private def withSources(sources: Map[String, String])(body: (Site, File) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-suffix")
    try
      val dir: File = path.toFile
      sources.foreach: (relative, content) =>
        Files.write(File(dir, relative), content)
      val target: File = File(dir, "_site")
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(target.getAbsolutePath),
        treatErrorsAsWarnings = true,
        logLevel = Level.WARN
      ))
      site.generate()
      body(site, target)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))
