package org.podval.tools.publish.site

import org.podval.tools.publish.TempSite
import org.apache.pdfbox.Loader
import org.apache.pdfbox.text.PDFTextStripper
import org.podval.tools.publish.js.GoogleFonts
import org.podval.tools.publish.page.{EmbeddedAsset, PdfNamedDestinations, StoreAxis}
import org.podval.tools.publish.util.{Files, Git}
import org.scalatest.BeforeAndAfterAll
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File

final class SiteSpec extends AnyFunSuite, BeforeAndAfterAll:
  private val repositoryRoot: File =
    val anchor = getClass.getResource("/anchor.txt")
    require(anchor != null, "missing test resource /anchor.txt")
    File(anchor.toURI)
      .getParentFile // resources
      .getParentFile // test
      .getParentFile // src
      .getParentFile // root

  private val sourceDirectory: File = File(repositoryRoot, "src/test/site")
  private val targetDirectory: File = File(repositoryRoot, "build/test-site")

  override def beforeAll(): Unit =
    super.beforeAll()
    Site(SiteOptions(
      sourceDirectoryPath = sourceDirectory.getAbsolutePath,
      targetDirectoryNameOpt = Some(targetDirectory.getAbsolutePath),
      treatErrorsAsWarnings = true,
      logLevel = Level.WARN
    )).generate()

  private def html(relative: String): String =
    htmlRaw(relative).replaceAll("\\s+", " ").replace("= ", "=")

  private def assertNoCitationMeta(page: String): Unit =
    assert(!page.contains("citation_"), page)
    assert(!page.contains("z:itemType"), page)
    assert(!page.contains("z:archiveLocation"), page)

  private def dataCitation(page: String): String =
    val key: String = """data-citation=""""
    val at: Int = page.indexOf(key)
    assert(at >= 0, page)
    val start: Int = at + key.length
    page.substring(start, page.indexOf('"', start))

  private def htmlRaw(relative: String): String =
    val file: File = File(targetDirectory, relative)
    assert(file.isFile, s"missing $relative under $targetDirectory")
    Files.read(file)

  private def htmlOpen(page: String): String =
    val start: Int = page.indexOf("<html")
    assert(start >= 0, page)
    val end: Int = page.indexOf(">", start)
    assert(end >= 0, page)
    page.substring(start, end + 1)

  private def tagAt(page: String, id: String): String =
    val at: Int = page.indexOf(id)
    assert(at >= 0, page)
    val start: Int = page.lastIndexOf("<", at)
    val end: Int = page.indexOf(">", at)
    page.substring(start, end + 1)

  private def assertCitationInDocumentLinks(page: String): Unit =
    val linksAt: Int = page.indexOf("""class="document-links"""")
    assert(linksAt >= 0, page)
    val links: String = page.substring(linksAt, page.indexOf("</p>", linksAt))
    assert(links.contains("""class="citation-copy""""), links)
    val metaAt: Int = page.indexOf("""class="page-meta"""")
    assert(metaAt >= 0, page)
    val meta: String = page.substring(metaAt, page.indexOf("</div>", metaAt))
    assert(!meta.contains("citation-copy"), meta)

  private val readerConfig: String =
    """title: T
      |description: D
      |domain: t.test
      |author: A
      |email: a@t.test
      |""".stripMargin

  private val choiceHtml: String =
    "<p><choice><abbr>W</abbr><expan>ChoiceMarker</expan></choice></p>\n"

  private def choiceTei(body: String): String =
    s"""<TEI>
       |  <teiHeader><fileDesc><titleStmt><title>t</title></titleStmt></fileDesc></teiHeader>
       |  <text><body><p>$body</p></body></text>
       |</TEI>
       |""".stripMargin

  private def headerChoiceTei: String =
    """<TEI>
      |  <teiHeader>
      |    <fileDesc><titleStmt><title>t</title></titleStmt></fileDesc>
      |    <profileDesc>
      |      <abstract><choice><abbr>W</abbr><expan>ChoiceMarker</expan></choice></abstract>
      |    </profileDesc>
      |  </teiHeader>
      |  <text><body><p>hello</p></body></text>
      |</TEI>
      |""".stripMargin

  private def rootStore(extra: Map[String, String]): Map[String, String] =
    Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "_terms.xml" ->
        """<?xml version="1.0" encoding="UTF-8"?>
          |<Terms>
          |  <term id="archive" selector="yes">
          |    <name lang="en" n="archive" plural="archives"/>
          |  </term>
          |</Terms>
          |""".stripMargin,
      "archive.xml" ->
        """<store>
          |  <by selector="archive">
          |    <file>rgada.xml</file>
          |  </by>
          |</store>
          |""".stripMargin,
      "archive/rgada.xml" ->
        """<collection n="1">
          |  <title>Case</title>
          |</collection>
          |""".stripMargin,
      "archive/rgada/900.xml" -> choiceTei("hello")
    ) ++ extra

  private def withReaderSite(files: Map[String, String])(body: File => Unit): Unit =
    readerSite(files)(site => body(site.targetDirectory))

  private def readerSite(files: Map[String, String])(body: Site => Unit): Unit =
    TempSite.withSite(files): (site, _) =>
      body(site)

  private def occurrences(haystack: String, needle: String): Int =
    haystack.split(java.util.regex.Pattern.quote(needle), -1).length - 1

  private def readerHtml(target: File, relative: String): String =
    TempSite.html(target, relative)

  private def assertExpansions(page: String): Unit =
    val tag: String = tagAt(page, """id="setting-abbr-expand"""")
    assert(tag.contains("""checked="checked""""), tag)

  private def assertNoExpansions(page: String): Unit =
    assert(!page.contains("""id="setting-abbr-expand""""), page)

  private def assertAbsorbedChoice(target: File, relative: String, marker: String): Unit =
    val page: String = readerHtml(target, relative)
    assert(page.contains(marker), page)
    assert(page.contains("ChoiceMarker"), page)
    assertExpansions(page)
    val home: String = readerHtml(target, "index.html")
    assert(!home.contains("ChoiceMarker"), home)
    assertExpansions(home)

  private def assertPostsFeed(page: String): Unit =
    assert(page.contains("""class="posts-feed""""), page)
    assert(page.contains("""href="/feed.xml""""), page)
    assert(page.contains("""title="RSS feed""""), page)
    assert(page.contains("""aria-label="RSS feed""""), page)
    assert(page.contains("fa-rss"), page)

  private def exists(relative: String): Unit =
    assert(File(targetDirectory, relative).isFile, s"missing $relative under $targetDirectory")

  test("generates into build/test-site, not _site under the fixture") {
    assert(targetDirectory.isDirectory, targetDirectory)
    assert(targetDirectory.getAbsolutePath.contains(s"${File.separator}build${File.separator}test-site"))
    assert(!File(sourceDirectory, "_site").exists)
  }

  test("writes synthetic pages, CSS, sitemap, robots, and feed") {
    exists("index.html")
    exists("errors.html")
    exists("tags.html")
    exists("posts.html")
    exists("sitemap.xml")
    exists("robots.txt")
    exists("feed.xml")
    exists("assets/css/style.css")
  }

  test("conflicting front matter and content titles are recorded") {
    val errors: String = html("errors.html")
    assert(errors.contains("ambiguous title"), errors)
    assert(errors.contains("title-conflict"), errors)
    assert(errors.contains("Front Matter Title"), errors)
    assert(errors.contains("Content Title"), errors)
    assert(!errors.contains("title-same"), errors)
    val page: String = html("title-conflict.html")
    assert(page.contains("Content Title"), page)
  }

  test("site header has a settings menu with glossary checkbox") {
    val home: String = html("index.html")
    assert(home.contains("""class="site-settings""""), home)
    assert(home.contains("""class="site-settings-toggle""""), home)
    assert(home.contains("fa-gear"), home)
    assert(home.contains("""id="setting-glossary-expand""""), home)
    assert(home.contains("""data-setting="glossary-expand""""), home)
    assert(home.contains("Term definitions and citations"), home)
    assert(!home.contains("Show glossary definitions in the text"), home)
    assert(!tagAt(home, """id="setting-glossary-expand"""").contains("checked"), home)
    assert(!home.contains("""id="setting-abbr-expand""""), home)
    assert(!home.contains("Abbreviation expansions and corrections"), home)
    assert(!home.contains("Show expansions and corrections in the text"), home)
    assert(home.contains("""class="site-settings-heading""""), home)
    assert(home.contains("""id="setting-in-text-label""""), home)
    assert(home.contains("""aria-labelledby="setting-in-text-label""""), home)
    assert(home.contains("In the text"), home)
    val headingAt: Int = home.indexOf("""id="setting-in-text-label"""")
    val headingBefore: String = home.slice((headingAt - 80).max(0), headingAt)
    assert(headingBefore.contains("<div"), headingBefore)
    assert(headingBefore.contains("""class="site-settings-heading""""), headingBefore)
    assert(!headingBefore.contains("<h2"), headingBefore)
    assert(!headingBefore.contains("<label"), headingBefore)
    val inTextSection: Int = home.indexOf("""aria-labelledby="setting-in-text-label"""")
    val inTextBefore: String = home.slice((inTextSection - 90).max(0), inTextSection)
    assert(inTextBefore.contains("""class="site-settings-section""""), inTextBefore)
    assert(inTextBefore.contains("""role="group""""), inTextBefore)
    assert(home.contains("""id="setting-transclusion-clean""""), home)
    assert(home.contains("""data-setting="transclusion-clean""""), home)
    assert(!tagAt(home, """id="setting-transclusion-clean"""").contains("checked"), home)
    assert(home.contains("Seamless transclusions"), home)
    assert(!home.contains("""id="setting-facsimile-aside""""), home)
    assert(!home.contains("Show the facsimile beside the text"), home)
    val colorAt: Int = home.indexOf("""id="setting-color-scheme-label"""")
    val glossaryAt: Int = home.indexOf("""id="setting-glossary-expand"""")
    val transclusionAt: Int = home.indexOf("""id="setting-transclusion-clean"""")
    assert(colorAt >= 0 && colorAt < headingAt && headingAt < glossaryAt && glossaryAt < transclusionAt, home)
    assert(home.split("""class="site-settings-section"""").length - 1 == 3, home)
    assert(!home.contains("glossary-expand-toggle"), home)
    assert(home.contains("""id="setting-color-scheme-label""""), home)
    assert(home.contains("Color scheme"), home)
    assert(home.contains("""name="color-scheme" value="system" checked="checked""""), home)
    assert(home.contains("""name="color-scheme" value="light""""), home)
    assert(home.contains("""name="color-scheme" value="dark""""), home)
    val head: String = home.substring(0, home.indexOf("</head>"))
    assert(head.contains("""data-color-schemes="system light dark""""), head)
    assert(head.contains("""data-apparatus-modes="distinct plain hidden""""), head)
    assert(head.contains("abbr-expand"), head)
    assert(head.contains("""data-settings-default-on="abbr-expand facsimile-aside""""), head)
    assert(!head.contains("/assets/js/facsimile-aside.js"), head)
    assert(!home.contains("/assets/js/facsimile-aside.js"), home)
    assert(head.contains("[data-setting]"), head)
    assert(head.contains("localStorage"), head)
    assert(head.contains("prefers-color-scheme"), head)
    assert(head.contains("color-scheme-dark"), head)
    assert(head.contains("site-color-scheme"), head)
    val mathJaxAt: Int = home.indexOf("tex-mml-chtml.js")
    val processEscapesAt: Int = home.indexOf("processEscapes")
    assert(processEscapesAt >= 0 && mathJaxAt > processEscapesAt, home)
    val tokens: String = html("assets/css/tokens.css")
    assert(tokens.contains("html.color-scheme-dark"), tokens)
    assert(tokens.contains("@media screen"), tokens)
    assert(tokens.contains("#1e69d8"), tokens)
    assert(tokens.contains("#5b93e6"), tokens)
    assert(tokens.contains("--note-editorial: #5b2fd6"), tokens)
    assert(tokens.contains("--note-editorial: #c4b5fd"), tokens)
    assert(tokens.contains("--highlight: #f0ee9a"), tokens)
    assert(tokens.contains("--highlight: #3d3b1f"), tokens)
    assert(!tokens.contains("--note-editorial: var(--important)"), tokens)
    assert(!tokens.contains("--note-color: var(--danger)"), tokens)
    val proseBacklink: String = html("assets/css/prose.css")
    val backlinkAt: Int = proseBacklink.indexOf(".backlink {")
    assert(backlinkAt >= 0, proseBacklink)
    val backlinkBlock: String = proseBacklink.substring(backlinkAt, proseBacklink.indexOf("}", backlinkAt))
    assert(backlinkBlock.contains("color: var(--text-color)"), backlinkBlock)
    val graph: String = html("assets/js/graph.js")
    assert(graph.contains("--graph-label-color"), graph)
    assert(graph.contains("site-color-scheme"), graph)
  }

  test("main sheet is the last head stylesheet and the settings script is not a body script") {
    val home: String = html("index.html")
    val split: Int = home.indexOf("</head>")
    val head: String = home.substring(0, split)
    val body: String = home.substring(split)
    val lastSheet: Int = head.lastIndexOf("""rel="stylesheet"""")
    assert(lastSheet >= 0, head)
    assert(
      head.substring(lastSheet, head.indexOf(">", lastSheet)).contains("""href="/assets/css/style.css""""),
      head
    )
    assert(!body.contains("localStorage"), body)
  }

  test("Google Fonts load from head links before the main sheet, not from a CSS import") {
    val home: String = htmlRaw("index.html")
    val head: String = home.substring(0, home.indexOf("</head>"))
    val styles: Int = head.indexOf("""<link rel="preconnect" href="https://fonts.googleapis.com"""")
    val files: Int = head.indexOf("""<link rel="preconnect" href="https://fonts.gstatic.com" crossorigin="anonymous"""")
    val sheet: Int = head.indexOf(s"""<link rel="stylesheet" href="${GoogleFonts.stylesheetUrl.replace("&", "&amp;")}"""")
    val main: Int = head.indexOf("""href="/assets/css/style.css"""")
    assert(styles >= 0 && files > styles && sheet > files && main > sheet, head)
    assert(GoogleFonts.stylesheetUrl.endsWith("&display=swap"), GoogleFonts.stylesheetUrl)
    List("tokens", "base", "chrome", "facsimile-aside", "prose", "tei", "print", "style").foreach: name =>
      assert(!htmlRaw(s"assets/css/$name.css").contains("fonts.googleapis.com"), name)
  }

  test("theme.css is linked after style.css only when the scan published it") {
    val styleHref: String = """href="/assets/css/style.css""""
    val themeHref: String = """href="/assets/css/theme.css""""
    val marker: String = "--background-color: #f6f1e6"
    val theme: String = s":root { $marker; }\n"

    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n"
    )): target =>
      val page: String = readerHtml(target, "index.html")
      val inHead: String = page.substring(0, page.indexOf("</head>"))
      assert(inHead.contains(styleHref), inHead)
      assert(!inHead.contains(themeHref), inHead)
      assert(!File(target, "assets/css/theme.css").exists, target)

    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "assets/css/theme.css" -> theme
    )): target =>
      val published: String = readerHtml(target, "assets/css/theme.css")
      assert(published.contains(marker), published)
      val page: String = readerHtml(target, "index.html")
      val inHead: String = page.substring(0, page.indexOf("</head>"))
      val styleAt: Int = inHead.indexOf(styleHref)
      val themeAt: Int = inHead.indexOf(themeHref)
      assert(styleAt >= 0 && themeAt > styleAt, inHead)
      val errors: String = readerHtml(target, "errors.html")
      assert(!errors.contains("Duplicates for the path /assets/css/theme.css"), errors)

    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "_site_ignore" -> "/assets/css/theme.css\n",
      "assets/css/theme.css" -> theme
    )): target =>
      val page: String = readerHtml(target, "index.html")
      val inHead: String = page.substring(0, page.indexOf("</head>"))
      assert(!inHead.contains(themeHref), inHead)
      assert(!File(target, "assets/css/theme.css").exists, target)
  }

  test("fixture home has no apparatus menu and no data-apparatus attribute") {
    val home: String = html("index.html")
    assert(!home.contains("""name="apparatus-add""""), home)
    assert(!home.contains("""name="apparatus-del""""), home)
    assert(!home.contains("""name="apparatus-see""""), home)
    assert(!home.contains("data-apparatus-enabled"), home)
    assert(!home.contains("""data-apparatus=""""), home)
    assert(!htmlOpen(home).contains("data-apparatus-kinds"), htmlOpen(home))
    val head: String = home.substring(0, home.indexOf("</head>"))
    assert(head.contains("""words("data-apparatus-names")"""), head)
    assert(head.contains("data-apparatus-names"), head)
    val prose: String = html("assets/css/prose.css")
    assert(!prose.contains("z-index: -1"), prose)
    assert(prose.contains("html.apparatus-add-hidden"), prose)
    assert(prose.contains("--note-editorial"), prose)
    assert(prose.contains("font-style: italic"), prose)
    assert(prose.contains("[data-apparatus=\"del\"]"), prose)
    assert(prose.contains("text-decoration: line-through"), prose)
    assert(prose.contains(".footnote:target"), prose)
    assert(prose.contains("a.footnote-link:target"), prose)
    assert(prose.contains("text-indent: 0"), prose)
    assert(prose.contains("max-width: min(24em, calc(100vw - 1.5rem))"), prose)
    val dateTipAt: Int = prose.indexOf(".date-tip {")
    assert(dateTipAt >= 0, prose)
    val dateTipBlock: String = prose.substring(dateTipAt, prose.indexOf("}", dateTipAt))
    assert(dateTipBlock.contains("width: max-content"), dateTipBlock)
    assert(dateTipBlock.contains("max-width: calc(100vw - 1.5rem)"), dateTipBlock)
    assert(!dateTipBlock.contains("min(24em"), dateTipBlock)
    assert(dateTipBlock.contains("overflow-x: auto"), dateTipBlock)
    assert(!dateTipBlock.contains("max-width: none"), dateTipBlock)
    assert(prose.contains(".date-tip th"), prose)
    assert(prose.contains("position: static"), prose)
    assert(prose.contains(".date-tip table"), prose)
    val chromeOverflow: String = html("assets/css/chrome.css")
    val headerAt: Int = chromeOverflow.indexOf("table.document-header {")
    assert(headerAt >= 0, chromeOverflow)
    val headerBlock: String = chromeOverflow.substring(headerAt, chromeOverflow.indexOf("}", headerAt))
    assert(headerBlock.contains("overflow: visible"), headerBlock)
    val chrome: String = html("assets/css/chrome.css")
    assert(chrome.contains("border-top: 2px solid var(--border-color-03)"), chrome)
    assert(chrome.contains("flex-direction: row"), chrome)
    assert(chrome.contains("flex-wrap: nowrap"), chrome)
    assert(chrome.contains("flex: 1 1 0"), chrome)
    assert(!chrome.contains("border-top: 5px solid"), chrome)
    val tokens: String = html("assets/css/tokens.css")
    assert(tokens.contains("--header-bar: 2.75rem"), tokens)
    assert(tokens.contains("--header-height: var(--header-bar)"), tokens)
    assert(!prose.contains("content: \"(\""), prose)
    val tei: String = html("assets/css/tei.css")
    assert(tei.contains("l[lineno]"), tei)
    assert(tei.contains("l[n]"), tei)
    assert(tei.contains("inset-inline-start: 0"), tei)
    assert(tei.contains("padding-inline-start: 2.5em"), tei)
    assert(tei.contains("text-indent: -1.25em"), tei)
    assert(tei.contains("text-indent: 0"), tei)
    assert(tei.contains("hi[rend~=\"superscript\"]"), tei)
    assert(tei.contains("font-size: smaller"), tei)
    assert(!tei.contains("left: 2em"), tei)
    assert(!tei.contains("hi[rend=\"superscript\"]"), tei)
    val pbAt: Int = tei.indexOf("a.pb {")
    assert(pbAt >= 0, tei)
    val pbBlock: String = tei.substring(pbAt, tei.indexOf("}", pbAt))
    assert(pbBlock.contains("white-space: nowrap"), pbBlock)
    val runAt: Int = tei.indexOf("div.pb-run {")
    assert(runAt >= 0, tei)
    val runBlock: String = tei.substring(runAt, tei.indexOf("}", runAt))
    assert(runBlock.contains("margin: 0.75em 0"), runBlock)
    assert(tei.contains("choice > expan"), tei)
    assert(tei.contains("font-style: italic"), tei)
    assert(tei.contains("html.abbr-expand-off"), tei)
    val tipAt: Int = prose.indexOf("html.abbr-expand-off choice > expan,")
    assert(tipAt >= 0, prose)
    val tipBlock: String = prose.substring(tipAt, prose.indexOf("}", tipAt))
    assert(tipBlock.contains("html.abbr-expand-off choice > reg"), tipBlock)
    assert(tipBlock.contains("display: none"), tipBlock)
    assert(tipBlock.contains("position: absolute"), tipBlock)
    assert(tipBlock.contains("inset-inline-start: 0"), tipBlock)
    assert(!tipBlock.contains("font-style: italic"), tipBlock)
    val abbrFontAt: Int = prose.indexOf("html.abbr-expand-off choice > expan,\nhtml.abbr-expand-off choice > corr,\nhtml.abbr-expand-off choice > reg {\n    font-style: normal;")
    assert(abbrFontAt >= 0, prose)
    val clearedAt: Int = tei.indexOf("html.abbr-expand-off choice > expan:before")
    val clearedBlock: String = tei.substring(clearedAt, tei.indexOf("}", clearedAt))
    assert(clearedBlock.contains("choice orig + reg:before"), clearedBlock)
    assert(clearedBlock.contains("choice reg + orig:before"), clearedBlock)
    assert(clearedBlock.contains("choice orig + reg:after"), clearedBlock)
    assert(clearedBlock.contains("choice reg + orig:after"), clearedBlock)
    assert(clearedBlock.contains("content: none"), clearedBlock)
    val hoverAt: Int = tei.indexOf("@media (hover: hover) and (pointer: fine)")
    assert(hoverAt >= 0, tei)
    val hoverOpen: Int = tei.indexOf("{", hoverAt)
    val hoverInner: Int = tei.indexOf("}", hoverOpen)
    val hoverClose: Int = tei.indexOf("}", hoverInner + 1)
    val hoverBlock: String = tei.substring(hoverAt, hoverClose)
    assert(hoverBlock.contains("choice:hover > reg"), hoverBlock)
    assert(!hoverBlock.contains("focus-within"), hoverBlock)
    assert(tei.indexOf("choice:focus-within > reg") > hoverClose, tei)
    val expanItalic: Int = tei.indexOf("choice > expan {")
    assert(expanItalic >= 0, tei)
    val expanItalicBlock: String = tei.substring(expanItalic, tei.indexOf("}", expanItalic))
    assert(expanItalicBlock.contains("font-style: italic"), expanItalicBlock)
    assert(!expanItalicBlock.contains("reg"), expanItalicBlock)
    val chromeCss: String = html("assets/css/chrome.css")
    assert(chromeCss.contains("""[data-apparatus-kind="del"]"""), chromeCss)
    assert(chromeCss.contains("text-decoration: line-through"), chromeCss)
    val headingCss: Int = chromeCss.indexOf(".site-settings-heading {")
    assert(headingCss >= 0, chromeCss)
    val headingBlock: String = chromeCss.substring(headingCss, chromeCss.indexOf("}", headingCss))
    assert(headingBlock.contains("margin: 0 0 var(--space-2)"), headingBlock)
    assert(!headingBlock.contains("cursor"), headingBlock)
    val printCss: String = html("assets/css/print.css")
    assert(printCss.contains("details.admonition::details-content"), printCss)
    assert(printCss.contains(".year-index details::details-content"), printCss)
    assert(printCss.contains("details.collection-gap::details-content"), printCss)
    assert(printCss.contains("table.collection-index"), printCss)
    assert(printCss.contains("break-inside: auto"), printCss)
    assert(printCss.contains("display: table-header-group"), printCss)
    assert(printCss.contains("html.abbr-expand-off choice > expan"), printCss)
    val printTip: Int = printCss.indexOf("html.abbr-expand-off choice > expan,")
    assert(printTip >= 0, printCss)
    val printTipBlock: String = printCss.substring(printTip, printCss.indexOf("}", printTip))
    assert(printTipBlock.contains("html.abbr-expand-off choice > reg"), printTipBlock)
    assert(printTipBlock.contains("display: inline"), printTipBlock)
    assert(printTipBlock.contains("position: static"), printTipBlock)
    assert(!printTipBlock.contains("font-style: italic"), printTipBlock)
    val printItalic: Int = printCss.indexOf("html.abbr-expand-off choice > expan {")
    assert(printItalic >= 0, printCss)
    val printItalicBlock: String = printCss.substring(printItalic, printCss.indexOf("}", printItalic))
    assert(printItalicBlock.contains("font-style: italic"), printItalicBlock)
    assert(!printItalicBlock.contains("reg"), printItalicBlock)
    val parenBefore: Int = printCss.indexOf("html.abbr-expand-off choice abbr + expan:before")
    val parenBeforeBlock: String = printCss.substring(parenBefore, printCss.indexOf("}", parenBefore))
    assert(parenBeforeBlock.contains("choice orig + reg:before"), parenBeforeBlock)
    assert(parenBeforeBlock.contains("choice reg + orig:before"), parenBeforeBlock)
    assert(parenBeforeBlock.contains("""content: " (""""), parenBeforeBlock)
    val parenAfter: Int = printCss.indexOf("html.abbr-expand-off choice abbr + expan:after")
    val parenAfterBlock: String = printCss.substring(parenAfter, printCss.indexOf("}", parenAfter))
    assert(parenAfterBlock.contains("choice orig + reg:after"), parenAfterBlock)
    assert(parenAfterBlock.contains("choice reg + orig:after"), parenAfterBlock)
    assert(parenAfterBlock.contains("""content: ")""""), parenAfterBlock)
  }

  test("collection column titles stick to the page") {
    val chrome: String = html("assets/css/chrome.css")
    val start: Int = chrome.indexOf(".collection-scroll {")
    val block: String = chrome.substring(start, chrome.indexOf("}", start))
    assert(!block.contains("overflow"), block)
    assert(chrome.contains("max-width: 800px"), chrome)
    assert(chrome.contains("min-width: 801px"), chrome)
    assert(chrome.contains("max-width: 960px"), chrome)
    assert(chrome.contains("overflow: visible"), chrome)
    assert(chrome.contains("attr(data-label)"), chrome)
  }

  test("in-page jumps clear the sticky header") {
    val base: String = html("assets/css/base.css")
    assert(base.contains("scroll-margin-top: calc(var(--sticky-offset) + 0.75rem)"), base)
    assert(base.contains("top: var(--sticky-offset)"), base)
    assert(base.contains("font-size: 1.1em"), base)
    assert(base.contains(""":not(html)[lang="he" i]"""), base)
    assert(base.contains(""":not(html)[lang="yi" i]"""), base)
    assert(base.contains(""":not(html)[lang="he" i] [lang="he" i]"""), base)
    assert(base.contains(""":not(html)[lang="yi" i], :not(html)[lang^="yi-" i], :not(html)[lang^="yi_" i] { font-size: 1.1em;"""), base)
    assert(!base.contains("""[lang="yi" i], [lang^="yi-" i], [lang^="yi_" i] { font-size: 1.1em;"""), base)
    assert(!base.contains("scroll-margin-top: calc(var(--header-height) + 6px + 0.75rem)"), base)
    assert(!base.contains("scroll-margin-top: calc(var(--header-height) + 3px + 0.75rem)"), base)
    assert(base.contains("max-width: 800px"), base)
    val narrowAt: Int = base.indexOf("@media screen and (max-width: 800px)")
    assert(narrowAt >= 0, base)
    val narrowBlock: String = base.substring(narrowAt, base.indexOf("table[rendition", narrowAt))
    assert(narrowBlock.contains("top: 0"), narrowBlock)
    assert(base.contains("z-index: 1"), base)
    assert(!base.contains("scroll-padding-top"), base)
  }

  test("media queries use literal breakpoints, not custom properties") {
    val chrome: String = html("assets/css/chrome.css")
    val prose: String = html("assets/css/prose.css")
    val base: String = html("assets/css/base.css")
    assert(chrome.contains("max-width: 600px"), chrome)
    assert(chrome.contains("max-width: 480px"), chrome)
    assert(chrome.contains("min-width: 1100px"), chrome)
    assert(chrome.contains("max-width: 960px"), chrome)
    assert(prose.contains("min-width: 800px"), prose)
    assert(!chrome.contains("max-width: var(--on-"), chrome)
    assert(!chrome.contains("min-width: var(--on-"), chrome)
    assert(!base.contains("max-width: var(--on-"), base)
    val tokensBreak: String = html("assets/css/tokens.css")
    assert(tokensBreak.contains("480px"), tokensBreak)
    assert(tokensBreak.contains("600px"), tokensBreak)
    assert(tokensBreak.contains("800px"), tokensBreak)
    assert(tokensBreak.contains("960px"), tokensBreak)
    assert(tokensBreak.contains("1100px"), tokensBreak)
    assert(tokensBreak.contains("1312px"), tokensBreak)
    assert(tokensBreak.contains("--sticky-offset:"), tokensBreak)
    assert(tokensBreak.contains("--spacing-unit:"), tokensBreak)
    List("base.css", "chrome.css", "prose.css", "tei.css", "print.css", "facsimile-aside.css").foreach: name =>
      val sheet: String = html(s"assets/css/$name")
      assert(!sheet.contains("var(--spacing-unit"), s"$name still uses a legacy spacing alias")
    assert(chrome.contains("html.wide .page-content > .wrapper"), chrome)
    assert(chrome.contains("--content-width: 1800px"), chrome)
    assert(!html("assets/css/style.css").contains("custom-variables"), html("assets/css/style.css"))
  }

  test("facsimile aside layout is a screen row at 1312px and hidden in print") {
    val style: String = html("assets/css/style.css")
    val chromeAt: Int = style.indexOf("chrome.css")
    val asideAt: Int = style.indexOf("facsimile-aside.css")
    assert(chromeAt >= 0 && asideAt > chromeAt, style)
    val imported: List[String] = EmbeddedAsset.importedStyleSheets.map(name => s"""@import "$name.css"""")
    imported.foldLeft(0): (from, needle) =>
      val at: Int = style.indexOf(needle, from)
      assert(at >= from, s"missing or out of order $needle in $style")
      at + needle.length
    EmbeddedAsset.importedStyleSheets.foreach: name =>
      assert(
        EmbeddedAsset.resourcesList.exists(_.toString == s"/assets/css/$name.css"),
        name
      )
    val css: String = html("assets/css/facsimile-aside.css")
    assert(css.contains("@media screen and (min-width: 1312px)"), css)
    assert(css.contains("html.facsimile-aside:not(.facsimile-aside-off)"), css)
    assert(css.contains("flex: 0 0 auto"), css)
    assert(css.contains("object-fit: contain"), css)
    assert(css.contains("box-sizing: border-box"), css)
    assert(css.contains("position: sticky"), css)
    assert(css.contains("top: var(--sticky-offset)"), css)
    assert(
      css.contains("height: calc(100dvh - var(--sticky-offset) - var(--space-6) - var(--space-3))"),
      css
    )
    assert(css.contains("max-width: var(--content-width)"), css)
    assert(css.contains("article.page:has(.toc) > .page-body > :has(> .toc)"), css)
    assert(css.contains("display: block"), css)
    assert(css.contains("article.page:has(.toc) > .page-body > :has(> .toc) > .toc"), css)
    assert(css.contains("position: static"), css)
    assert(css.contains("top: auto"), css)
    assert(css.contains("max-height: none"), css)
    assert(css.contains("overflow: visible"), css)
    assert(css.contains("align-self: auto"), css)
    assert(css.contains("a.pb[data-facsimile-blank]"), css)
    assert(
      css.contains("min-height: calc(100dvh - var(--sticky-offset) - var(--space-6) - var(--space-3))"),
      css
    )
    assert(css.contains("aside.transclusion a.pb[data-facsimile-blank]"), css)
    val blankAt: Int = css.indexOf("a.pb[data-facsimile-blank]")
    val screenAt: Int = css.indexOf("@media screen and (min-width: 1312px)")
    assert(screenAt >= 0 && blankAt > screenAt, css)
    val cueAt: Int = css.indexOf("a.facsimile-cue")
    assert(cueAt > screenAt, css)
    val cueRule: String = css.substring(cueAt, css.indexOf("}", cueAt))
    assert(cueRule.contains("display: none"), cueRule)
    val chrome: String = html("assets/css/chrome.css")
    assert(chrome.contains(".document-links a.facsimile-cue {"), chrome)
    assert(chrome.contains("min-height: 1.5rem"), chrome)
    val pb: String = html("assets/css/tei.css")
    val pbAt: Int = pb.indexOf("a.pb {")
    assert(pbAt >= 0 && pb.substring(pbAt, pb.indexOf("}", pbAt)).contains("min-height: 1.5rem"), pb)
    assert(!css.contains("scroll-padding-top"), css)
    assert(!css.contains("html.facsimile "), css)
    assert(!css.contains("filter"), css)
    assert(!css.contains("invert"), css)
    assert(!css.contains("--content-width:"), css)
    assert(html("assets/css/tokens.css").contains("--content-width: 800px"))
    val printCss: String = html("assets/css/print.css")
    val hideAt: Int = printCss.indexOf("aside.facsimile-aside")
    assert(hideAt >= 0, printCss)
    assert(printCss.substring(hideAt, hideAt + 80).contains("display: none"), printCss)
    val script: String = html("assets/js/facsimile-aside.js")
    assert(script.contains("1312"), script)
    assert(script.contains("data-facsimile-src"), script)
    assert(script.contains(".pb[aria-current]"), script)
    assert(!script.contains("a.pb[aria-current]"), script)
    assert(script.contains("aside.transclusion"), script)
    assert(script.contains("preventDefault"), script)
    assert(script.contains("getComputedStyle"), script)
    assert(script.contains("requestAnimationFrame"), script)
    assert(script.contains("replaceState"), script)
    assert(!script.contains("scrollIntoView"), script)
  }

  test("header pages come from site config in listed order") {
    val home: String = html("index.html")
    val about: Int = home.indexOf("""href="/about.html"""")
    val posts: Int = home.indexOf("""href="/posts.html"""")
    assert(about >= 0, home)
    assert(posts >= 0, home)
    assert(about < posts, home)
  }

  test("home page wiki links resolve") {
    val page: String = html("index.html")
    assert(page.contains("Site Publisher Fixture"), page)
    assert(page.contains("""href="/notes.html""""), page)
    assert(page.contains("""href="/mermaid.html""""), page)
    assert(page.contains("""href="/glossary.html""""), page)
    assert(page.contains("""href="/cite.html""""), page)
    assert(page.contains("""href="/chunked.html""""), page)
    assert(page.contains("""href="/chunked/""""), page)
    assert(page.contains("""href="/book.html""""), page)
    assert(page.contains("""href="/about.html""""), page)
    assert(page.contains("""href="/tei-sample.html""""), page)
    assert(page.contains("""href="/docbook-sample.html""""), page)
    assert(!page.contains("unresolved-link"), page)
  }

  test("Markdown notes: table, task-list IR, footnotes, fenced scala") {
    val page: String = html("notes.html")
    assert(page.contains("<table"), page)
    assert(page.contains(">1</td>") || page.contains(">1</th>") || page.contains(">1<"), page)
    assert(page.contains("""class="task-list""""), page)
    assert(page.contains("""class="task-list-item""""), page)
    assert(page.contains("task-list-item-checkbox"), page)
    assert(page.contains("open the box"), page)
    assert(page.contains("done already"), page)
    assert(!page.contains("&nbsp;"), page)
    assert(!page.contains("&amp;nbsp;"), page)
    assert(page.contains("""class="footnote-ref""""), page)
    assert(page.contains("""class="footnote-tip""""), page)
    assert(page.contains("Markdown footnote body"), page)
    assert(page.contains("""</strong><span class="footnote-ref""""), page)
    assert(page.contains("""class="footnotes""""), page)
    assert(page.contains("table-with-notes"), page)
    assert(page.contains("table-footnotes"), page)
    assert(page.contains("""id="_table_1_fn_a""""), page)
    assert(page.contains("""data-footnote-scope="table""""), page)
    assert(page.contains("Table cell note"), page)
    assert(page.contains("""id="_footnote_1""""), page)
    assert(page.contains("language-scala"), page)
    assert(page.contains("xs.map(f)"), page)
    assert(page.contains("styles/default.min.css"), page)
    assert(page.contains("""data-hljs-theme="light""""), page)
    assert(page.contains("styles/dark.min.css"), page)
    assert(page.contains("""data-hljs-theme="dark""""), page)
    assert(page.contains("""media="not all""""), page)
    assert(page.contains("""class="admonition""""), page)
    assert(page.contains("""data-type="tip""""), page)
    assert(page.contains("Save time"), page)
    assert(page.contains("""class="aside""""), page)
    assert(page.contains("From Markdown"), page)
    assert(page.contains("""class="quote""""), page)
    assert(page.contains("A Markdown quotation"), page)
    assert(page.contains("<del"), page)
    assert(page.contains("struck out"), page)
    assert(page.contains("""class="figure""""), page)
    assert(page.contains("""src="/pixel.svg""""), page)
    assert(page.contains("A Markdown figure"), page)
    assert(page.contains("""class="pdf-embed""""), page)
    assert(page.contains("""data="/sample.pdf""""), page)
    assert(page.contains("""type="application/pdf""""), page)
    assert(page.contains("<video"), page)
    assert(page.contains("""src="/clip.mp4""""), page)
    assert(page.contains("unresolved-link"), page)
    assert(page.contains("missing-page"), page)
    assert(page.contains("unresolved-asset"), page)
    assert(page.contains("missing.png"), page)
    assert(page.contains("""class="backlinks""""), page)
    exists("notes-alias.html")
    val alias: String = html("notes-alias.html")
    assert(alias.contains("/notes.html"), alias)
    assert(alias.toLowerCase.contains("refresh"), alias)
    val errors: String = html("errors.html")
    assert(errors.contains("unresolved"), errors)
    assert(errors.contains("missing-page"), errors)
    assert(errors.contains("missing asset"), errors)
    assert(errors.contains("missing.png"), errors)
  }

  test("fenced mermaid loads Pele and keeps the inline module raw") {
    val page: String = htmlRaw("mermaid.html")
    assert(page.contains("language-mermaid"), page)
    assert(page.contains("flowchart LR"), page)
    assert(page.contains("cdn.jsdelivr.net/npm/pele@1.8.0/dist/pele.js"), page)
    assert(page.contains("mount(el, el.textContent)"), page)
    assert(!page.contains("mermaid.esm.min.mjs"), page)
    assert(!page.contains("mermaid.initialize"), page)
    val at: Int = page.indexOf("mount(el, el.textContent)")
    assert(at >= 0, page)
    val script: String = page.substring(page.lastIndexOf("<script", at), page.indexOf("</script>", at))
    assert(!script.contains("&lt;"), script)
    assert(!script.contains("&amp;"), script)
    val notes: String = htmlRaw("notes.html")
    assert(!notes.contains("pele.js"), notes)
    assert(!notes.contains("mermaid.esm.min.mjs"), notes)
    val base: String = html("assets/css/base.css")
    assert(base.contains("--pele-font: var(--base-font-family)"), base)
  }

  test("permalink prefix /short/child resolves under the aliased directory") {
    exists("short.html")
    val shortAlias: String = html("short.html")
    assert(shortAlias.contains("/aliased/"), shortAlias)
    assert(shortAlias.toLowerCase.contains("refresh"), shortAlias)
    exists("aliased/index.html")
    exists("aliased/child.html")
    exists("aliased/255.2.html")
    val aliased: String = html("aliased/index.html")
    assert(aliased.contains("""href="/aliased/child.html""""), aliased)
    assert(aliased.contains("""href="/aliased/255.2.html""""), aliased)
    assert(!aliased.contains("unresolved-link"), aliased)
    val child: String = html("aliased/child.html")
    assert(child.contains("""class="page-path""""), child)
    assert(child.contains("""aria-hidden="true""""), child)
    val errors: String = html("errors.html")
    assert(!errors.contains("/short/child"), errors)
    assert(!errors.contains("/short/255.2"), errors)
  }

  test("Markdown glossary IAL yields term ids and hover tips") {
    val page: String = html("glossary.html")
    assert(page.contains("""class="glossary""""), page)
    assert(page.contains("""class="glossary-item""""), page)
    assert(page.contains("""id="posuk""""), page)
    assert(page.contains("""class="glossary-ref""""), page)
    assert(page.contains("""class="glossary-tip""""), page)
    assert(page.contains("a verse"), page)
  }

  test("Markdown APA cites become #bibl- links; unknown keys are recorded") {
    val page: String = html("cite.html")
    assert(page.contains("""href="#bibl-knuth79""""), page)
    assert(page.contains("""id="bibl-knuth79""""), page)
    assert(page.contains("""id="bibl-lamport94""""), page)
    assert(page.contains("Knuth") || page.toLowerCase.contains("knuth"), page)
    assert(page.contains("unresolved-citation"), page)
    assert(page.contains("missing-key"), page)
    val errors: String = html("errors.html")
    assert(errors.contains("unknown citation"), errors)
    assert(errors.contains("missing-key"), errors)
    assert(!File(targetDirectory, "library.bib").exists, "library.bib must not be published")
    assert(!File(targetDirectory, "_bibliography.bib").exists)
  }

  test("chunked Markdown writes a TOC chunk and per-section pages") {
    exists("chunked.html")
    val toc: String = html("chunked/index.html")
    assert(toc.contains("Preamble of the chunked document"), toc)
    assert(toc.contains("""src="/pixel.svg""""), toc)
    assert(toc.contains("Table of Contents"), toc)
    assert(toc.contains("""rel="canonical" href="https://fixture.test/chunked/""""), toc)
    assert(!toc.contains("https://fixture.test/chunked/index.html"), toc)
    assert(!toc.contains("Alpha preamble, before subsections"), toc)
    assert(!toc.contains("""class="directory""""), toc)
    assert(!File(targetDirectory, "chunked/chunked.html").exists)
    val alpha: String = html("chunked/Alpha.html")
    assert(alpha.contains("Alpha preamble, before subsections"), alpha)
    assert(!alpha.contains("First leaf"), alpha)
    val one: String = html("chunked/Alpha-One.html")
    assert(one.contains("First leaf"), one)
    assert(!one.contains("Second leaf"), one)
    val two: String = html("chunked/Alpha-Two.html")
    assert(two.contains("Second leaf"), two)
    val beta: String = html("chunked/Beta.html")
    assert(beta.contains("Beta has no children"), beta)
  }

  test("header format icons: chunked HTML ↔ one-page HTML; PDF when present") {
    val full: String = html("chunked.html")
    assert(full.contains("""class="nav-item page-format""""), full)
    assert(full.contains("""href="/chunked/""""), full)
    assert(full.contains("""title="Chunked HTML""""), full)
    assert(full.contains("fa-table-list"), full)
    assert(!full.contains("""href="/chunked.pdf""""), full)
    assert(!full.contains("""title="One-page HTML""""), full)

    val toc: String = html("chunked/index.html")
    assert(toc.contains("""href="/chunked.html""""), toc)
    assert(toc.contains("""title="One-page HTML""""), toc)
    assert(toc.contains("fa-file-lines"), toc)
    assert(!toc.contains("""title="Chunked HTML""""), toc)
    val alpha: String = html("chunked/Alpha.html")
    assert(alpha.contains("""href="/chunked.html""""), alpha)
    assert(alpha.contains("""title="One-page HTML""""), alpha)

    val glossary: String = html("glossary.html")
    assert(glossary.contains("""href="/glossary.pdf""""), glossary)
    assert(glossary.contains("""title="PDF""""), glossary)
    assert(glossary.contains("fa-file-pdf"), glossary)
    assert(!glossary.contains("""title="Chunked HTML""""), glossary)

    val notes: String = html("notes.html")
    assert(!notes.contains("""class="nav-item page-format""""), notes)

    val home: String = html("index.html")
    assert(!home.contains("""href="/glossary.pdf""""), home)
  }

  test("AsciiDoc book: checklist IR, table, footnote, citation, glossary") {
    val page: String = html("book.html")
    assert(page.contains("""class="task-list""""), page)
    assert(page.contains("open the chapter"), page)
    assert(page.contains("done the chapter"), page)
    assert(!page.contains("""class="checklist""""), page)
    assert(page.contains("<table"), page)
    assert(page.contains("""class="footnote-ref""""), page)
    assert(page.contains("AsciiDoc footnote body"), page)
    assert(page.contains("Clinging AsciiDoc"), page)
    assert(page.contains("""</strong><span class="footnote-ref""""), page)
    assert(page.contains("""href="#bibl-knuth79""""), page)
    assert(page.contains("""id="bibl-knuth79""""), page)
    assert(page.contains("""id="knuth-book""""), page)
    assert(page.contains("""href="#knuth-book""""), page)
    assert(page.contains("Art of Computer Programming"), page)
    assert(page.contains("""class="citation-ref""""), page)
    assert(page.contains("""class="citation-tip""""), page)
    assert(page.contains("glossary-item"), page)
    assert(page.contains("""id="posuk""""), page)
    assert(page.contains("verse"), page)
    assert(page.contains("""class="glossary-ref""""), page)
    assert(page.contains("""class="callout""""), page)
    assert(page.contains("""class="callout-list""""), page)
    assert(page.contains("Library import"), page)
    assert(page.contains("""class="admonition""""), page)
    assert(page.contains("""data-type="note""""), page)
    assert(page.contains("Auxiliary information"), page)
    assert(page.contains("""class="aside""""), page)
    assert(page.contains("Auxiliary content"), page)
    assert(page.contains("""class="quote""""), page)
    assert(page.contains("""class="quote-title""""), page)
    assert(page.contains("A title"), page)
    assert(page.contains("A little rebellion"), page)
    assert(page.contains("""class="quote-attribution""""), page)
    assert(page.contains("Jefferson"), page)
    assert(page.contains("Papers"), page)
    assert(page.contains("<del"), page)
    assert(page.contains("obsolete phrase"), page)
    assert(!page.contains("line-through"), page)
    assert(page.contains("""class="figure""""), page)
    assert(page.contains("pixel.svg"), page)
    assert(page.contains("A figure caption"), page)
    assert(!page.contains("imageblock"), page)
    assert(page.contains("""class="pdf-embed""""), page)
    assert(page.contains("sample.pdf"), page)
    assert(page.contains("<video"), page)
    assert(page.contains("clip.mp4"), page)
    assert(!page.contains("videoblock"), page)
  }

  test("HTML about: table, task-list IR, glossary, header nav, citation IR") {
    val page: String = html("about.html")
    assert(page.contains("<table"), page)
    assert(page.contains("""class="task-list""""), page)
    assert(page.contains("html-open"), page)
    assert(page.contains("html-done"), page)
    assert(page.contains("""id="html-term""""), page)
    assert(page.contains("defined in HTML"), page)
    assert(page.contains("""class="glossary-ref""""), page)
    assert(page.contains("""href="#bibl-knuth79""""), page)
    assert(page.contains("""id="bibl-knuth79""""), page)
    assert(page.contains("""class="aside""""), page)
    assert(page.contains("already"), page)
    assert(page.contains("""class="quote""""), page)
    assert(page.contains("HTML quotation"), page)
    assert(page.contains("""class="quote-attribution""""), page)
    assert(page.contains("Work"), page)
    assert(page.contains("<del"), page)
    assert(page.contains("HTML struck"), page)
    assert(page.contains("HTML footnote body"), page)
    assert(page.contains("""</em><span class="footnote-ref""""), page)
    assert(page.contains("""class="figure""""), page)
    assert(page.contains("pixel.svg"), page)
    assert(page.contains("HTML figure"), page)
    assert(page.contains("""class="pdf-embed""""), page)
    assert(page.contains("sample.pdf"), page)
    assert(page.contains("<video"), page)
    assert(page.contains("clip.mp4"), page)
    val home: String = html("index.html")
    assert(home.contains("""href="/about.html""""), home)
  }

  test("TEI sample: endnote, table, glossary, code, and quote") {
    val page: String = html("tei-sample.html")
    assert(page.contains("""class="page-title""""), page)
    assert(page.contains("TEI Sample"), page)
    assert(page.contains("TEI endnote body"), page)
    assert(page.contains("""class="footnote-ref""""), page)
    assert(page.contains("Clinging note"), page)
    assert(page.contains("""this<span class="footnote-ref""""), page)
    assert(page.contains("""</hi><span class="footnote-ref""""), page)
    assert(page.contains("<table"), page)
    assert(page.contains(">A<") || page.contains(">A</"), page)
    assert(page.contains("glossary-item"), page)
    assert(page.contains("""id="posuk""""), page)
    assert(page.contains("verse"), page)
    assert(page.contains("""class="glossary-ref""""), page)
    assert(page.contains("language-scala"), page)
    assert(page.contains("xs.map(f)"), page)
    assert(page.contains("""class="quote""""), page)
    assert(page.contains("A TEI quotation"), page)
    assert(page.contains("""class="quote-attribution""""), page)
    assert(page.contains("Jefferson"), page)
    assert(page.contains("Papers"), page)
    assert(page.contains("<del"), page)
    assert(page.contains("TEI struck"), page)
    assert(page.contains("""class="figure""""), page)
    assert(page.contains("pixel.svg"), page)
    assert(page.contains("A TEI figure"), page)
    assert(page.contains("""class="bibliography""""), page)
    assert(page.contains("""id="knuth79""""), page)
    assert(page.contains("""id="lamport94""""), page)
    assert(page.contains("""href="#knuth79""""), page)
    assert(page.contains("Knuth 1979"), page)
    assert(page.contains("""class="citation-ref""""), page)
    assert(page.contains("""class="citation-tip""""), page)
    assert(page.contains("lamport94"), page)
    assert(page.contains("""href="#bibl-knuth79""""), page)
    assert(page.contains("""id="bibl-knuth79""""), page)
    assert(page.contains("""class="csl-entry""""), page)
  }

  test("DocBook sample: title, section, paragraph") {
    val page: String = html("docbook-sample.html")
    assert(page.contains("DocBook Sample"), page)
    assert(page.contains("A DocBook paragraph"), page)
    assert(page.contains("Introduction"), page)
    assert(page.contains("""class="section""""), page)
    assert(page.contains("<p"), page)
    assert(!page.contains("<para"), page)
    assert(page.contains("DocBook footnote body"), page)
    assert(page.contains("""class="footnote-ref""""), page)
    assert(page.contains("Clinging note"), page)
    assert(page.contains("""this<span class="footnote-ref""""), page)
    assert(page.contains("""</em><span class="footnote-ref""""), page)
    assert(page.contains("<table"), page)
    assert(page.contains(">A<") || page.contains(">A</"), page)
    assert(page.contains("glossary-item"), page)
    assert(page.contains("""id="posuk""""), page)
    assert(page.contains("verse"), page)
    assert(page.contains("""class="glossary-ref""""), page)
    assert(page.contains("language-scala"), page)
    assert(page.contains("xs.map(f)"), page)
    assert(page.contains("""class="quote""""), page)
    assert(page.contains("A DocBook quotation"), page)
    assert(page.contains("""class="quote-attribution""""), page)
    assert(page.contains("Jefferson"), page)
    assert(page.contains("<del"), page)
    assert(page.contains("DocBook struck"), page)
    assert(page.contains("""class="figure""""), page)
    assert(page.contains("pixel.svg"), page)
    assert(page.contains("A DocBook figure"), page)
    assert(page.contains("""class="admonition""""), page)
    assert(page.contains("Auxiliary information"), page)
    assert(page.contains("""class="aside""""), page)
    assert(page.contains("From DocBook"), page)
    assert(page.contains("""class="callout""""), page)
    assert(page.contains("Library import"), page)
    assert(page.contains("<video"), page)
    assert(page.contains("clip.mp4"), page)
    assert(page.contains("""class="bibliography""""), page)
    assert(page.contains("""id="knuth79""""), page)
    assert(page.contains("""id="lamport94""""), page)
    assert(page.contains("""href="#knuth79""""), page)
    assert(page.contains("Knuth 1979"), page)
    assert(page.contains("""class="citation-ref""""), page)
    assert(page.contains("""class="citation-tip""""), page)
    assert(page.contains("lamport94"), page)
    assert(page.contains("""href="#bibl-knuth79""""), page)
    assert(page.contains("""id="bibl-knuth79""""), page)
    assert(page.contains("""class="csl-entry""""), page)
  }

  test("dated post is published and listed") {
    val post: String = html("2026/08/01/hello.html")
    assert(post.contains("Hello from a post"), post)
    assert(!post.contains("""class="citation-copy""""), post)
    val postLinksAt: Int = post.indexOf("""class="document-links"""")
    assert(postLinksAt >= 0, post)
    val postLinks: String = post.substring(postLinksAt, post.indexOf("</p>", postLinksAt))
    assert(postLinks.contains("""class="source-link""""), postLinks)
    val postMetaAt: Int = post.indexOf("""class="page-meta"""")
    assert(postMetaAt >= 0, post)
    val postMeta: String = post.substring(postMetaAt, post.indexOf("</div>", postMetaAt))
    assert(!postMeta.contains("source-link"), postMeta)
    assert(!post.contains("citation_"), post)
    assert(!post.contains("z:itemType"), post)
    assert(!post.contains("z:archiveLocation"), post)
    assert(post.contains("""name="author" content="Test Author""""), post)
    assert(post.contains("""href="/notes.html""""), post)
    val posts: String = html("posts.html")
    assert(posts.contains("/2026/09/01/why%20not.html"), posts)
    assert(posts.contains("/2026/08/01/hello.html"), posts)
    assert(!posts.contains("/2026/07/01/earlier.html"), posts)
    assert(!posts.contains("/2026/06/01/oldest.html"), posts)
    assert(posts.contains("""class="pagination""""), posts)
    assert(posts.contains("""class="post-excerpt""""), posts)
    assert(posts.contains("Greeting from the newest fixture post"), posts)
    val posts2: String = html("posts/2.html")
    assert(posts2.contains("/2026/07/01/earlier.html"), posts2)
    assert(posts2.contains("/2026/06/01/oldest.html"), posts2)
    assert(!posts2.contains("/2026/08/01/hello.html"), posts2)
    assert(!posts2.contains("""class="post-excerpt""""), posts2)
    assertPostsFeed(posts)
    assertPostsFeed(posts2)
    assert(!html("case29/001.html").contains("posts-feed"))
    Seq("index.html", "posts.html", "posts/2.html", "case29/001.html", "notes.html").foreach: relative =>
      val page: String = html(relative)
      assert(!page.contains("""class="site-footer""""), relative)
      assert(!page.contains("footer-feed"), relative)
      assert(!page.contains("social-media-list"), relative)
      assert(!page.contains("contact-list"), relative)
    val sitemap: String = html("sitemap.xml")
    assert(sitemap.contains("/posts.html"), sitemap)
    assert(sitemap.contains("/posts/2.html"), sitemap)
    val tags: String = html("tags.html")
    assert(tags.contains("fixture"), tags)
  }

  test("Playwright PDF of glossary: page count, named dest, text") {
    val pdf: File = File(targetDirectory, "glossary.pdf")
    assert(pdf.isFile, s"missing glossary.pdf under $targetDirectory")
    val document = Loader.loadPDF(pdf)
    try
      val pages: Int = document.getNumberOfPages
      assert(pages >= 1, s"expected at least one page, got $pages")
      val text: String = PDFTextStripper().getText(document).replaceAll("\\s+", " ")
      assert(text.contains("a verse"), text)
    finally
      document.close()
    val dests: Map[String, Int] = PdfNamedDestinations.pageByName(pdf)
    assert(dests.get("posuk").exists(_ >= 1), dests)
  }

  test("sitemap, robots, and feed mention generated pages") {
    val declaration: String = """<?xml version="1.0" encoding="UTF-8"?>"""
    val sitemapRaw: String = htmlRaw("sitemap.xml")
    assert(sitemapRaw.startsWith(s"$declaration\n<urlset"), sitemapRaw)
    val sitemap: String = html("sitemap.xml")
    assert(sitemap.contains("<loc>https://fixture.test/</loc>"), sitemap)
    assert(sitemap.contains("<loc>https://fixture.test/case29/</loc>"), sitemap)
    assert(sitemap.contains("<loc>https://fixture.test/stores/</loc>"), sitemap)
    assert(!sitemap.contains("/index.html"), sitemap)
    assert(sitemap.contains("https://fixture.test/stores-index.html"), sitemap)
    assert(sitemap.contains("https://fixture.test/notes.html"), sitemap)
    assert(sitemap.contains("<loc>https://fixture.test/About%3F.html</loc>"), sitemap)
    assert(sitemap.contains("<loc>https://fixture.test/Cloud%20Notes.html</loc>"), sitemap)
    assert(sitemap.contains("<loc>https://fixture.test/книги.html</loc>"), sitemap)
    assert(sitemap.contains("<loc>https://fixture.test/2026/09/01/why%20not.html</loc>"), sitemap)
    assert(!sitemap.contains("About?.html"), sitemap)
    assert(!sitemap.contains("Cloud Notes"), sitemap)
    assert(!sitemap.contains("why not"), sitemap)
    assert(!sitemap.contains("notes-alias"), sitemap)
    assert(!sitemap.contains("about-alias"), sitemap)
    assert(!sitemap.contains("/assets/"), sitemap)
    assert(!sitemap.contains("/errors.html"), sitemap)
    val robots: String = html("robots.txt")
    assert(robots.contains("User-agent: *"), robots)
    assert(robots.contains("Allow: /"), robots)
    assert(robots.contains("https://fixture.test/sitemap.xml"), robots)
    assert(!sitemap.contains("/404.html"), sitemap)
    exists("404.html")
    val notFound: String = html("404.html")
    assert(notFound.contains("""name="robots" content="noindex""""), notFound)
    val errorsPage: String = html("errors.html")
    assert(errorsPage.contains("""name="robots" content="noindex""""), errorsPage)
    val feedRaw: String = htmlRaw("feed.xml")
    assert(feedRaw.startsWith(s"$declaration\n<feed"), feedRaw)
    val feed: String = html("feed.xml")
    assert(feed.contains("hello"), feed)
    assert(feed.contains("Greeting from the newest fixture post"), feed)
    assert(feed.contains("<name>Test Author</name>"), feed)
    assert(feed.contains("""<title type="text">Site Publisher Fixture</title>"""), feed)
    assert(feed.contains("""<title type="text">hello</title>"""), feed)
    assert(!feed.contains("""<title type="html">"""), feed)
  }

  test("pages advertise the Atom feed") {
    val page: String = html("index.html")
    assert(page.contains("""rel="alternate""""), page)
    assert(page.contains("""type="application/atom+xml""""), page)
    assert(page.contains("""href="https://fixture.test/feed.xml""""), page)
    assert(page.contains("""title="Site Publisher Fixture""""), page)
    val feed: String = html("feed.xml")
    assert(feed.contains("Site Publisher"), feed)
    assert(feed.contains("https://github.com/dubinsky/site-publisher"), feed)
  }

  test("internal URLs encode reserved characters and leave a fragment raw") {
    val home: String = html("index.html")
    assert(home.contains("""href="/About%3F.html""""), home)
    assert(home.contains("""href="/About%3F.html#Mark""""), home)
    assert(home.contains("""href="/Cloud%20Notes.html""""), home)
    assert(home.contains("""href="/книги.html""""), home)
    assert(!home.contains("About?.html"), home)
    assert(!home.contains("Cloud Notes.html"), home)
    val question: String = html("About?.html")
    assert(question.contains("""rel="canonical" href="https://fixture.test/About%3F.html""""), question)
    assert(question.contains("""property="og:url" content="https://fixture.test/About%3F.html""""), question)
    val cyrillic: String = html("книги.html")
    assert(cyrillic.contains("""rel="canonical" href="https://fixture.test/книги.html""""), cyrillic)
    val refresh: String = htmlRaw("about-alias.html")
    assert(refresh.contains("URL=/About%3F.html"), refresh)
    val feed: String = html("feed.xml")
    assert(feed.contains("https://fixture.test/2026/09/01/why%20not.html"), feed)
    assert(!feed.contains("why not.html"), feed)
  }

  test("home page SEO: site title, description, canonical, WebSite") {
    val page: String = html("index.html")
    assert(page.contains("<title>Site Publisher Fixture</title>"), page)
    assert(page.contains("""name="generator""""), page)
    assert(page.contains("Site Publisher (https://github.com/dubinsky/site-publisher)"), page)
    assert(page.contains("""name="description""""), page)
    assert(page.contains("End-to-end fixture for site-publisher tests"), page)
    assert(page.contains("""rel="canonical" href="https://fixture.test/""""), page)
    assert(!page.contains("https://fixture.test/index.html"), page)
    assert(page.contains("""property="og:type""""), page)
    assert(page.contains("""content="website""""), page)
    assert(page.contains("""property="og:locale""""), page)
    assert(page.contains("""content="en_US""""), page)
    assert(page.contains("""name="twitter:card""""), page)
    assert(!page.contains("""name="twitter:site""""), page)
    assert(page.contains("""content="summary""""), page)
    assert(page.contains(""""@type":"WebSite""""), page)
    assert(!page.contains("itemtype="), page)
  }

  test("post SEO: titled with site, article type, BlogPosting") {
    val page: String = html("2026/08/01/hello.html")
    assert(page.contains("<title>hello | Site Publisher Fixture</title>"), page)
    assert(page.contains("""property="og:type""""), page)
    assert(page.contains("""content="article""""), page)
    assert(page.contains("""property="article:published_time""""), page)
    assert(page.contains("2026-08-01"), page)
    assert(page.contains(""""@type":"BlogPosting""""), page)
    assert(!page.contains("itemtype="), page)
    assert(page.contains("""href="https://fixture.test/2026/08/01/hello.html""""), page)
  }

  test("ordinary page SEO is WebPage") {
    val page: String = html("notes.html")
    assert(page.contains("<title>notes | Site Publisher Fixture</title>"), page)
    assert(page.contains(""""@type":"WebPage""""), page)
    assert(!page.contains("itemtype="), page)
  }

  test("root store gets collections tree and flat index") {
    exists("stores-collections.html")
    exists("stores-index.html")
    val tree: String = html("stores-collections.html")
    assert(tree.contains("""class="tree-index""""), tree)
    assert(tree.contains("<title>Tree |"), tree)
    assert(tree.contains("zebra"), tree)
    val flat: String = html("stores-index.html")
    assert(flat.contains("Collections"), flat)
  }

  test("store index lists includes in document order; extras error; hops are not pages") {
    val listing: String = html("stores/index.html")
    val zebraHref: Int = listing.indexOf("""href="/stores/note/zebra.html"""")
    val appleHref: Int = listing.indexOf("""href="/stores/note/apple.html"""")
    assert(zebraHref >= 0, listing)
    assert(appleHref >= 0, listing)
    assert(zebraHref < appleHref, listing)
    assert(listing.contains("note:"), listing)
    assert(listing.contains("store-header"), listing)
    assert(!listing.contains("<tei-head>"), listing)
    assert(listing.contains("store-name"), listing)
    assert(listing.contains("Stores Fixture"), listing)
    assert(!htmlOpen(listing).contains("""class="wide""""), htmlOpen(listing))
    // The class, not the substring: a branch name in the GitHub link can contain "page-body".
    val postContent: String = listing.substring(listing.indexOf("""class="page-body""""))
    assert(!postContent.contains("Stores Fixture"), postContent)
    assert(!postContent.contains("store-name"), postContent)
    assert(!postContent.contains("store-by"), postContent)
    assert(!postContent.contains("note:"), postContent)
    assert(!listing.contains("xi:include"), listing)
    assert(!listing.contains("apple body"), listing)
    assert(!listing.contains("zebra body"), listing)
    assert(!listing.contains("stray"), listing)
    assert(!listing.contains("/stores/note/ghost"), listing)
    assert(!File(targetDirectory, "stores/note/index.html").isFile)
    exists("stores/note/zebra.html")
    exists("stores/note/apple.html")
    assert(!File(targetDirectory, "stores/note/stray.html").isFile)
    val zebra: String = html("stores/note/zebra.html")
    assert(zebra.contains("""class="page-header""""), zebra)
    assert(!zebra.contains("store-header"), zebra)
    assert(!zebra.contains("""class="store-path""""), zebra)
    assert(!zebra.contains("""class="page-path""""), zebra)
    assert(!zebra.contains("""href="/stores/index.html""""), zebra)
    assert(!zebra.contains("Stores Fixture"), zebra)
    assert(zebra.contains("""<h1 class="page-title">Zebra</h1>"""), zebra)
    assert(!zebra.contains("note zebra"), zebra)
    assert(zebra.contains("zebra body"), zebra)
    assert(zebra.contains("""href="/stores/note/apple.html""""), zebra)
    assert(!zebra.contains("""href="/stores/note/index.html""""), zebra)
    assert(zebra.contains("""class="source-link""""), zebra)
    val apple: String = html("stores/note/apple.html")
    assert(apple.contains("""class="page-header""""), apple)
    assert(!apple.contains("store-header"), apple)
    assert(apple.contains("""<h1 class="page-title">Apple</h1>"""), apple)
    assert(!apple.contains("note apple"), apple)
    assert(apple.contains("apple body"), apple)
    assert(apple.contains("""href="/stores/note/zebra.html""""), apple)
    assert(apple.contains("""class="source-link""""), apple)
    assert(dataCitation(apple).startsWith(
      "Apple. Site Publisher Fixture (fixture.test). https://fixture.test/stores/note/apple.html."
    ), apple)
    assert(apple.contains("""name="z:itemType" content="webpage""""), apple)
    assert(apple.contains("""name="citation_public_url" content="https://fixture.test/stores/note/apple.html""""), apple)
    assert(!apple.contains("z:archiveLocation"), apple)
    assert(!apple.contains("citation_journal_title"), apple)
    val errors: String = html("errors.html")
    assert(errors.contains("not in store"), errors)
    assert(errors.contains("stray"), errors)
    assert(errors.contains("unresolved"), errors)
    assert(errors.contains("ghost.md"), errors)
  }

  test("a second by resolves its own file and the catalog axis stays the first") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "_terms.xml" ->
        """<?xml version="1.0" encoding="UTF-8"?>
          |<Terms>
          |  <term id="book" selector="yes">
          |    <name lang="en" n="book" plural="books"/>
          |  </term>
          |</Terms>
          |""".stripMargin,
      "shelf.xml" ->
        """<store>
          |  <by selector="book">
          |    <file>a.xml</file>
          |  </by>
          |  <by selector="case">
          |    <file>b.xml</file>
          |  </by>
          |</store>
          |""".stripMargin,
      "shelf/book/a.xml" ->
        """<store>
          |  <title>A</title>
          |</store>
          |""".stripMargin,
      "shelf/case/b.xml" ->
        """<store>
          |  <title>B</title>
          |</store>
          |""".stripMargin
    )): target =>
      assert(File(target, "shelf/book/a.html").isFile)
      assert(File(target, "shelf/case/b.html").isFile)
      assert(!File(target, "shelf/book/index.html").isFile)
      assert(!File(target, "shelf/case/index.html").isFile)
      val shelf: String = readerHtml(target, "shelf/index.html")
      val byAt: Int = shelf.indexOf("""class="store-by"""")
      assert(byAt >= 0, shelf)
      val byLine: String = shelf.substring(byAt, shelf.indexOf("</l>", byAt))
      assert(byLine.contains("book:"), byLine)
      assert(!byLine.contains("case"), byLine)
      assert(shelf.contains("""href="/shelf/book/a.html""""), shelf)
      assert(shelf.contains("""href="/shelf/case/b.html""""), shelf)
  }

  test("a slashed file name is an error and publishes no store children") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "closed.xml" ->
        """<store>
          |  <file>note/zebra.md</file>
          |</store>
          |""".stripMargin,
      "closed/note/zebra.md" -> "Zebra.\n",
      "closed/stray.md" -> "Stray.\n"
    )): target =>
      val errors: String = readerHtml(target, "errors.html")
      assert(errors.contains("store file 'note/zebra.md' is not a file name"), errors)
      assert(!File(target, "closed/note/zebra.html").isFile)
      assert(!File(target, "closed/stray.html").isFile)
      assert(File(target, "closed/index.html").isFile)
  }

  test("a whitespace-only file does not close the store directory") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "open.xml" ->
        """<store>
          |  <file>   </file>
          |</store>
          |""".stripMargin,
      "open/stray.md" -> "Stray.\n"
    )): target =>
      assert(File(target, "open/index.html").isFile)
      assert(File(target, "open/stray.html").isFile)
      val errors: String = readerHtml(target, "errors.html")
      assert(!errors.contains("is not a file name"), errors)
      assert(!errors.contains("unresolved store include"), errors)
  }

  test("a file under a slashed selector is not published") {
    readerSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "closed.xml" ->
        """<store>
          |  <by selector="a/b">
          |    <file>zebra.md</file>
          |  </by>
          |</store>
          |""".stripMargin,
      "closed/zebra.md" -> "Zebra.\n",
      "closed/stray.md" -> "Stray.\n"
    )): site =>
      val target: File = site.targetDirectory
      val closed = site.pages.pages.find(_.sourcePath.exists(_.toString == "/closed.xml")).get
      val store = closed.store.get
      assert(store.axis == StoreAxis.Bad("a/b"), store.axis)
      assert(store.hasMembershipList)
      assert(store.resolvedPaths(closed.sourcePath.get).isEmpty, store.resolvedPaths(closed.sourcePath.get))
      assert(!site.pages.pages.exists(_.sourcePath.exists(_.toString == "/closed/zebra.md")))
      assert(!site.pages.pages.exists(_.sourcePath.exists(_.toString == "/closed/stray.md")))
      assert(!File(target, "closed/zebra.html").isFile)
      assert(!File(target, "closed/a/b/zebra.html").isFile)
      assert(!File(target, "closed/stray.html").isFile)
      assert(File(target, "closed/index.html").isFile)
      val errors: String = readerHtml(target, "errors.html")
      assert(occurrences(errors, "selector 'a/b' is not a file name") == 1, errors)
      assert(!errors.contains("store file 'zebra.md'"), errors)
      assert(!errors.contains("unresolved store include 'zebra.md'"), errors)
  }

  test("a file under a dotdot selector is not published") {
    readerSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "closed.xml" ->
        """<store>
          |  <by selector="..">
          |    <file>zebra.md</file>
          |  </by>
          |</store>
          |""".stripMargin,
      "closed/zebra.md" -> "Zebra.\n"
    )): site =>
      val target: File = site.targetDirectory
      val closed = site.pages.pages.find(_.sourcePath.exists(_.toString == "/closed.xml")).get
      val store = closed.store.get
      assert(store.axis == StoreAxis.Bad(".."), store.axis)
      assert(store.resolvedPaths(closed.sourcePath.get).isEmpty, store.resolvedPaths(closed.sourcePath.get))
      assert(!site.pages.pages.exists(_.sourcePath.exists(_.toString == "/closed/zebra.md")))
      assert(!site.pages.pages.exists(_.path.toString == "/zebra.html"))
      assert(!File(target, "closed/zebra.html").isFile)
      assert(!File(target, "zebra.html").isFile)
      assert(File(target, "closed/index.html").isFile)
      val errors: String = readerHtml(target, "errors.html")
      assert(occurrences(errors, "selector '..' is not a file name") == 1, errors)
      assert(!errors.contains("store file 'zebra.md'"), errors)
      assert(!errors.contains("unresolved store include 'zebra.md'"), errors)
  }

  test("two identical bad selectors are one file-name row") {
    readerSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "closed.xml" ->
        """<store>
          |  <by selector="a/b"/>
          |  <by selector="a/b"/>
          |</store>
          |""".stripMargin
    )): site =>
      val errors: String = readerHtml(site.targetDirectory, "errors.html")
      assert(occurrences(errors, "selector 'a/b' is not a file name") == 1, errors)
  }

  test("a bare bad by does not close the store directory") {
    readerSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "open.xml" ->
        """<store>
          |  <by selector="a/b"/>
          |</store>
          |""".stripMargin,
      "open/stray.md" -> "Stray.\n"
    )): site =>
      val target: File = site.targetDirectory
      val open = site.pages.pages.find(_.sourcePath.exists(_.toString == "/open.xml")).get
      assert(!open.store.get.hasMembershipList)
      assert(File(target, "open/index.html").isFile)
      assert(File(target, "open/stray.html").isFile)
      val errors: String = readerHtml(target, "errors.html")
      assert(occurrences(errors, "selector 'a/b' is not a file name") == 1, errors)
  }

  test("a padded bad selector is reported trimmed") {
    readerSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "closed.xml" ->
        """<store>
          |  <by selector="  a/b  ">
          |    <file>zebra.md</file>
          |  </by>
          |</store>
          |""".stripMargin,
      "closed/zebra.md" -> "Zebra.\n"
    )): site =>
      val target: File = site.targetDirectory
      assert(!site.pages.pages.exists(_.sourcePath.exists(_.toString == "/closed/zebra.md")))
      assert(!File(target, "closed/zebra.html").isFile)
      val errors: String = readerHtml(target, "errors.html")
      assert(occurrences(errors, "selector 'a/b' is not a file name") == 1, errors)
      assert(!errors.contains("selector '  a/b  '"), errors)
  }

  test("a bad file and a bad selector each record one sentence") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "closed.xml" ->
        """<store>
          |  <by selector="a/b">
          |    <file>note/zebra.md</file>
          |  </by>
          |</store>
          |""".stripMargin
    )): target =>
      val errors: String = readerHtml(target, "errors.html")
      assert(occurrences(errors, "selector 'a/b' is not a file name") == 1, errors)
      assert(occurrences(errors, "store file 'note/zebra.md' is not a file name") == 1, errors)
  }

  test("a markup note under an internal store index keeps an empty page path") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "shelf/index.xml" ->
        """<store>
          |  <title>Shelf</title>
          |</store>
          |""".stripMargin,
      "shelf/pear.md" ->
        """# Pear
          |
          |pear body
          |""".stripMargin
    )): target =>
      val pear: String = readerHtml(target, "shelf/pear.html")
      assert(pear.contains("""class="page-header""""), pear)
      assert(!pear.contains("store-header"), pear)
      assert(pear.contains("""<h1 class="page-title">Pear</h1>"""), pear)
      assert(!pear.contains("""class="page-path""""), pear)
      assert(!pear.contains("""href="/shelf/index.html""""), pear)
      val shelf: String = readerHtml(target, "shelf/index.html")
      assert(shelf.contains("store-header"), shelf)
      assert(shelf.contains("""class="store-current""""), shelf)
  }

  test("same-stem prose is the store page, not a second page") {
    def times(haystack: String, needle: String): Int =
      haystack.split(java.util.regex.Pattern.quote(needle), -1).length - 1

    val store: String = html("sidecar/index.html")
    val head: String = store.substring(0, store.indexOf("</head>"))
    val storeHeaderAt: Int = store.indexOf("""class="store-header"""")
    val bodyAt: Int = store.indexOf("""class="page-body"""")
    val storeHeader: String = store.substring(storeHeaderAt, bodyAt)
    val body: String = store.substring(bodyAt)
    assert(storeHeader.contains("""class="store-current">Sidecar Heading</h1>"""), storeHeader)
    assert(!storeHeader.contains("Catalog Title"), storeHeader)
    assert(storeHeader.contains("Catalog abstract."), storeHeader)
    assert(!store.contains("Catalog Title"), store)
    assert(!store.contains("Sidecar Author"), store)
    assert(!store.contains("sidecar-tag"), store)
    assert(!store.contains("""lang="ru""""), store)
    assert(head.contains("<title>Sidecar Heading | Site Publisher Fixture</title>"), head)
    assert(head.contains("""property="og:title" content="Sidecar Heading""""), head)
    assert(head.contains("""name="twitter:title" content="Sidecar Heading""""), head)
    assert(head.contains(""""name":"Sidecar Heading""""), head)
    assert(head.contains(""""headline":"Sidecar Heading""""), head)
    assert(!head.contains("""property="og:title" content="Catalog Title""""), head)
    assert(!head.contains("""name="twitter:title" content="Catalog Title""""), head)
    assert(!head.contains(""""name":"Catalog Title""""), head)
    assert(!head.contains(""""headline":"Catalog Title""""), head)
    val proseAt: Int = body.indexOf("Sidecar paragraph text.")
    val listAt: Int = body.indexOf("""class="page-list"""")
    assert(proseAt >= 0 && listAt > proseAt, body)
    assert(!body.contains("Sidecar Heading"), body)
    assert(!body.contains("<h1"), body)
    assert(body.contains("Child Note"), body)
    assert(!body.contains("Stray"), body)
    assert(store.contains("publisher/src/test/site/sidecar/index.xml"), store)
    assert(!store.contains("sidecar/index.md"), store)
    assert(!File(targetDirectory, "sidecar/stray.html").isFile)
    assert(!File(targetDirectory, "sidecar.html").isFile)

    val collection: String = html("colside/index.html")
    val collectionHead: String = collection.substring(0, collection.indexOf("</head>"))
    val collectionHeaderAt: Int = collection.indexOf("""class="store-header"""")
    val collectionBodyAt: Int = collection.indexOf("""class="page-body"""")
    val collectionHeader: String = collection.substring(collectionHeaderAt, collectionBodyAt)
    val collectionBody: String = collection.substring(collectionBodyAt)
    assert(htmlOpen(collection).contains("""class="wide""""), htmlOpen(collection))
    assert(collectionHeader.contains("""class="store-current">Collection Prologue</h1>"""), collectionHeader)
    val currentAt: Int = collectionHeader.indexOf("""class="store-current"""")
    val currentLine: String = collectionHeader.substring(currentAt, collectionHeader.indexOf("</h1>", currentAt))
    assert(!currentLine.contains("Catalog Collection"), currentLine)
    assert(collectionHeader.contains("Collection abstract sentence."), collectionHeader)
    assert(collectionHead.contains("<title>Collection Prologue | Site Publisher Fixture</title>"), collectionHead)
    assert(collectionHead.contains("""property="og:title" content="Collection Prologue""""), collectionHead)
    assert(collectionHead.contains("""name="twitter:title" content="Collection Prologue""""), collectionHead)
    assert(collectionHead.contains(""""name":"Collection Prologue""""), collectionHead)
    assert(collectionHead.contains(""""headline":"Collection Prologue""""), collectionHead)
    assert(!collectionHead.contains("""property="og:title" content="Catalog Collection""""), collectionHead)
    assert(!collectionHead.contains("""name="twitter:title" content="Catalog Collection""""), collectionHead)
    assert(!collectionHead.contains(""""name":"Catalog Collection""""), collectionHead)
    assert(!collectionHead.contains(""""headline":"Catalog Collection""""), collectionHead)
    assert(collectionHead.contains("""name="citation_title" content="Catalog Collection""""), collectionHead)
    val paragraphAt: Int = collectionBody.indexOf("Collection prose paragraph.")
    val tableAt: Int = collectionBody.indexOf("""class="collection-index"""")
    assert(paragraphAt >= 0 && tableAt > paragraphAt, collectionBody)
    assert(!collectionBody.contains("Collection Prologue"), collectionBody)
    assert(!collectionBody.contains("<h1"), collectionBody)
    assert(!collection.contains("""class="page-list""""), collection)
    assert(!collection.contains("""class="document-header""""), collection)

    val two: String = html("twoside/index.html")
    val twoCurrentAt: Int = two.indexOf("""class="store-current"""")
    assert(twoCurrentAt >= 0, two)
    val twoClose: Int = two.indexOf("</h1>", twoCurrentAt)
    assert(twoClose > twoCurrentAt, two)
    val twoCurrent: String = two.substring(twoCurrentAt, twoClose)
    assert(twoCurrent.contains("Two Catalog"), twoCurrent)
    assert(!two.contains("Two Md Heading"), two)
    assert(!two.contains("Two Adoc Heading"), two)
    assert(!two.contains("Two md paragraph."), two)
    assert(!two.contains("Two adoc paragraph."), two)
    val third: String = html("thirdside/index.html")
    assert(third.contains("THIRD-HTML"), third)
    assert(!third.contains("THIRD-MD"), third)
    assert(!third.contains("""class="store-header""""), third)
    val broken: String = html("badxml/index.html")
    assert(broken.contains("BROKEN-MD paragraph."), broken)
    assert(broken.contains("""class="page-header""""), broken)
    assert(!broken.contains("""class="store-header""""), broken)
    assert(!broken.contains("malformed XML"), broken)
    val manual: String = html("manual/index.html")
    assert(manual.contains("Manual Catalog"), manual)
    assert(manual.contains("""class="store-header""""), manual)
    assert(!manual.contains("MANUAL-BESIDE"), manual)
    assert(!File(targetDirectory, "manual.html").isFile)
    val fm: String = html("fmstore/index.html")
    assert(fm.contains("""class="store-current">FM Heading</h1>"""), fm)
    assert(fm.contains("FM paragraph."), fm)
    assert(!fm.contains("FM Catalog"), fm)
    val amb: String = html("ambstore/index.html")
    assert(amb.contains("""class="store-current">Amb Heading</h1>"""), amb)
    assert(!amb.contains("Amb Catalog"), amb)

    val errors: String = html("errors.html")
    assert(times(errors, "/badxml/index.xml") == 1, errors)
    assert(errors.contains("malformed XML (XML)"), errors)
    assert(times(errors, "/fmstore/index.xml") == 1, errors)
    assert(errors.contains("Malformed FrontMatter"), errors)
    assert(times(errors, "/ambstore/index.xml") == 1, errors)
    assert(errors.contains("Ambiguous FrontMatter"), errors)
    assert(errors.contains("multiple prose sidecars for index: /twoside/index.adoc, /twoside/index.md"), errors)
    assert(!errors.contains("multiple markup files for index: /twoside/"), errors)
    assert(
      errors.contains("multiple markup files for index: /thirdside/index.html, /thirdside/index.md, /thirdside/index.xml"),
      errors
    )
    assert(!errors.contains("/thirdside/index.adoc"), errors)
    assert(errors.contains("both claim this directory"), errors)
    assert(errors.contains("/manual.md"), errors)
    assert(errors.contains("/manual/index.xml"), errors)
    assert(errors.contains("unresolved store include 'index.md' (/sidecar/index.xml)"), errors)
    assert(errors.contains("(/sidecar/stray.md)"), errors)
    assert(!errors.contains("(/sidecar/index.md)"), errors)
  }

  test("authored page links to the git file under the work tree") {
    val notes: String = html("notes.html")
    assert(notes.contains("https://github.com/dubinsky/site-publisher/blob/"), notes)
    assert(notes.contains("publisher/src/test/site/notes.md"), notes)
    assert(!notes.contains("x-access-token"), notes)
    assert(notes.contains("""class="page-meta""""), notes)
    assert(notes.contains("""class="source-link""""), notes)
    assert(notes.contains("""title="Source file on GitHub""""), notes)
    assert(notes.contains("""class="document-links""""), notes)
    val linksAt: Int = notes.indexOf("""class="document-links"""")
    val documentLinks: String = notes.substring(linksAt, notes.indexOf("</p>", linksAt))
    val link: String = tagAt(notes, """class="source-link"""")
    assert(documentLinks.contains(link), documentLinks)
    assert(documentLinks.contains("""class="citation-copy""""), documentLinks)
    assert(documentLinks.contains("fa-quote-right"), documentLinks)
    assert(documentLinks.contains("""class="source-link-label">GitHub</span>"""), documentLinks)
    assert(!documentLinks.contains("bullet-divider"), documentLinks)
    assert(documentLinks.indexOf("citation-copy") < documentLinks.indexOf("source-link"), documentLinks)
    val metaAt: Int = notes.indexOf("""class="page-meta"""")
    val pageMeta: String = notes.substring(metaAt, notes.indexOf("</div>", metaAt))
    assert(!pageMeta.contains("source-link"), pageMeta)
    assert(!pageMeta.contains("citation-copy"), pageMeta)
    val citation: String = dataCitation(notes)
    val git: Git = Git(sourceDirectory)
    val sha: String =
      try git.head.get.sha
      finally git.close()
    assert(citation.startsWith("notes. Site Publisher Fixture (fixture.test). https://fixture.test/notes.html. "), citation)
    assert(citation.endsWith(s"/blob/$sha/publisher/src/test/site/notes.md"), citation)
    assert(!citation.contains("Git hash"), citation)
    assert(link.contains("/blob/"), link)
    assert(link.contains("publisher/src/test/site/notes.md"), link)
    assert(!link.contains(sha), link)
    assert(!html("index.html").contains("""class="source-link""""), html("index.html"))
    assert(!html("aliased/index.html").contains("""class="source-link""""), html("aliased/index.html"))
    assert(notes.contains("""name="citation_title" content="notes""""), notes)
    assert(notes.contains("""name="citation_public_url" content="https://fixture.test/notes.html""""), notes)
    assert(notes.contains("""name="z:itemType" content="webpage""""), notes)
    assert(!notes.contains("z:archiveLocation"), notes)
    assert(!notes.contains("citation_author"), notes)
    assert(!notes.contains("citation_date"), notes)
    assert(!notes.contains("citation_journal_title"), notes)
    assert(!notes.contains("""name="author""""), notes)
  }

  test("a note cites its yaml author, a dated note stays a web page, and citation false omits the button") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "about.md" ->
        """---
          |title: About
          |author: Ada
          |---
          |Body.
          |""".stripMargin,
      "dated.md" ->
        """---
          |title: Dated
          |date: 2020-01-02
          |---
          |Body.
          |""".stripMargin,
      "quiet.md" ->
        """---
          |citation: false
          |---
          |Body.
          |""".stripMargin
    )): target =>
      val about: String = readerHtml(target, "about.html")
      assert(dataCitation(about) == "About. T (t.test). https://t.test/about.html. Author: Ada.", about)
      assert(about.contains("""name="citation_author" content="Ada""""), about)
      assert(about.contains("""name="author" content="Ada""""), about)
      assert(about.contains("""name="z:itemType" content="webpage""""), about)
      assert(!about.contains("z:archiveLocation"), about)
      assert(!about.contains("citation_date"), about)
      assert(!about.contains("citation_journal_title"), about)
      assert(about.contains(""""author":{"@type":"Person","name":"Ada"}"""), about)
      assertCitationInDocumentLinks(about)
      val dated: String = readerHtml(target, "dated.html")
      assert(dated.contains("""property="og:type" content="article""""), dated)
      assert(dated.contains("""name="citation_date" content="2020-01-02""""), dated)
      assert(dated.contains("""name="z:itemType" content="webpage""""), dated)
      assert(!dated.contains("z:archiveLocation"), dated)
      assert(!dated.contains("citation_journal_title"), dated)
      assert(!dated.contains("citation_author"), dated)
      assert(!dated.contains("""name="author""""), dated)
      assertCitationInDocumentLinks(dated)
      val quiet: String = readerHtml(target, "quiet.html")
      assert(!quiet.contains("""class="citation-copy""""), quiet)
      assert(!quiet.contains("citation_"), quiet)
      assert(!quiet.contains("z:itemType"), quiet)
      assert(!quiet.contains("z:archiveLocation"), quiet)
      assert(quiet.contains("""name="author" content="A""""), quiet)
  }

  test("collection index keeps the catalog header and a markup note under it uses the ordinary header") {
    val index: String = html("case29/index.html")
    assert(index.split("""class="citation-copy"""").length == 2, index)
    assert(index.contains("""name="z:itemType" content="document""""), index)
    assert(index.contains("""name="z:archiveLocation" content="29""""), index)
    assert(index.contains("""name="citation_publisher" content="Site Publisher Fixture""""), index)
    assert(dataCitation(index).startsWith(
      "29. Case 29. Site Publisher Fixture (fixture.test). https://fixture.test/case29/. "
    ), dataCitation(index))
    assert(index.contains("store-header"), index)
    assert(index.contains("Case 29"), index)
    assert(index.contains("""class="collection-index""""), index)
    assert(!index.contains("""class="page-list""""), index)
    assert(!index.contains("<tei-head>"), index)
    assert(htmlOpen(index).contains("""class="wide""""), htmlOpen(index))
    val doc: String = html("case29/001.html")
    assert(doc.contains("""class="page-header""""), doc)
    assert(!doc.contains("store-header"), doc)
    assert(doc.contains("""<h1 class="page-title">One</h1>"""), doc)
    assert(!doc.contains("""class="page-path""""), doc)
    assert(!doc.contains("""href="/case29/index.html""""), doc)
    assert(!doc.contains("Case 29"), doc)
    assert(!doc.contains("document 001"), doc)
    assert(!doc.contains("""class="store-current""""), doc)
    assert(doc.contains("""class="store-path-bar""""), doc)
    assert(doc.contains("""class="document-links""""), doc)
    assert(doc.contains("""class="source-link""""), doc)
    assert(!doc.contains("""class="citation-copy""""), doc)
    assert(!doc.contains("citation_"), doc)
    assert(!doc.contains("z:itemType"), doc)
    assert(!doc.contains("z:archiveLocation"), doc)
    assert(doc.contains("""class="page-meta""""), doc)
    assert(!doc.contains("<tei-head>document"), doc)
    assert(doc.contains("doc body"), doc)
    assert(!htmlOpen(doc).contains("""class="wide""""), htmlOpen(doc))
    val postContent: String = doc.substring(doc.indexOf("page-body"))
    assert(!postContent.contains("store-header"), postContent)
  }

  test("transclusion copies a section into a boxed embed") {
    val host: String = html("embed-host.html")
    assert(host.contains("""class="transclusion""""), host)
    assert(host.contains("""data-region="section""""), host)
    assert(host.contains("""data-source="/embed-target.html#Alpha""""), host)
    assert(host.contains("Embed Target § Alpha"), host)
    assert(host.contains("Alpha body"), host)
    assert(host.contains("transclusion-source"), host)
    assert(!host.contains("a.transclusion-link"), host)
    val css: String = html("assets/css/prose.css")
    assert(css.contains("html.transclusion-clean"), css)
    val notes: String = html("notes.html")
    assert(notes.contains("""data="/sample.pdf""""), notes)
    assert(!notes.contains("""class="transclusion""""), notes)
    val errors: String = html("errors.html")
    assert(errors.contains("unresolved transclusion"), errors)
    assert(errors.contains("NoSuch"), errors)
    val target: String = html("embed-target.html")
    assert(target.contains("Embedded in"), target)
    assert(target.contains("Embed Host"), target)
  }

  test("only [.add] shows Additions on a page that has no role") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "marked.adoc" -> "[.add]#added words#\n"
    )): target =>
      val home: String = readerHtml(target, "index.html")
      assert(!home.contains("added words"), home)
      assert(home.contains("Additions"), home)
      assert(!home.contains("Deletions"), home)
      assert(!home.contains("Sources"), home)
      assert(home.contains("""name="apparatus-add" value="distinct" checked="checked""""), home)
      assert(home.contains("[Marked]"), home)
      assert(!home.contains("""name="apparatus-del""""), home)
      assert(!home.contains("""name="apparatus-see""""), home)
      val open: String = htmlOpen(home)
      assert(open.contains("""data-apparatus-kinds="add""""), open)
      assert(!open.contains("""name="apparatus-add""""), open)
      assert(
        !open.split("\\s+").exists(token => token == "data-apparatus" || token.startsWith("data-apparatus=")),
        open
      )
      assert(home.contains("""name="apparatus-add""""), home)
  }

  test("supplied without [.add] has no apparatus group") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "doc.xml" -> choiceTei("<supplied>added words</supplied>")
    )): target =>
      val doc: String = readerHtml(target, "doc.html")
      assert(doc.contains("<supplied>"), doc)
      assert(!doc.contains("""name="apparatus-add""""), doc)
      assert(!doc.contains("Additions"), doc)
      assert(!htmlOpen(doc).contains("data-apparatus-kinds"), htmlOpen(doc))
      val home: String = readerHtml(target, "index.html")
      assert(!home.contains("""name="apparatus-add""""), home)
      assert(!htmlOpen(home).contains("data-apparatus-kinds"), htmlOpen(home))
  }

  test("a choice inside code does not show expansions") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "doc.xml" -> choiceTei("<code><choice><abbr>W</abbr><expan>ChoiceMarker</expan></choice></code>")
    )): target =>
      val doc: String = readerHtml(target, "doc.html")
      val codeAt: Int = doc.indexOf("<code>")
      val choiceAt: Int = doc.indexOf("<choice>")
      assert(codeAt >= 0 && choiceAt > codeAt, doc)
      assertNoExpansions(doc)
      assertNoExpansions(readerHtml(target, "index.html"))
  }

  test("a choice on one document shows expansions on another") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "one.xml" -> choiceTei("<choice><abbr>W</abbr><expan>ChoiceMarker</expan></choice>"),
      "two.md" -> "Plain page.\n"
    )): target =>
      val one: String = readerHtml(target, "one.html")
      assert(one.contains("ChoiceMarker"), one)
      val two: String = readerHtml(target, "two.html")
      assert(!two.contains("ChoiceMarker"), two)
      assertExpansions(two)
      val home: String = readerHtml(target, "index.html")
      assert(!home.contains("ChoiceMarker"), home)
      assertExpansions(home)
  }

  test("a choice in an absorbed years file shows expansions") {
    withReaderSite(rootStore(Map("archive-years.html" -> choiceHtml))): target =>
      assertAbsorbedChoice(target, "archive-years.html", """class="year-index"""")
      assert(!readerHtml(target, "archive-years.html").contains("""class="citation-copy""""))
      assertNoCitationMeta(readerHtml(target, "archive-years.html"))
  }

  test("a choice in an absorbed collections file shows expansions") {
    withReaderSite(rootStore(Map("archive-collections.html" -> choiceHtml))): target =>
      assertAbsorbedChoice(target, "archive-collections.html", """class="tree-index"""")
      assert(!readerHtml(target, "archive-collections.html").contains("""class="citation-copy""""))
      assertNoCitationMeta(readerHtml(target, "archive-collections.html"))
  }

  test("a choice in an absorbed flat index file shows expansions") {
    withReaderSite(rootStore(Map("archive-index.html" -> choiceHtml))): target =>
      assertAbsorbedChoice(target, "archive-index.html", """<h1 class="page-title">Collections</h1>""")
      assert(!readerHtml(target, "archive-index.html").contains("""class="citation-copy""""))
      assertNoCitationMeta(readerHtml(target, "archive-index.html"))
  }

  test("a choice in absorbed map prose shows expansions") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "_terms.xml" ->
        """<?xml version="1.0" encoding="UTF-8"?>
          |<Terms>
          |  <term id="case" selector="yes">
          |    <name lang="en" n="case" plural="cases"/>
          |  </term>
          |</Terms>
          |""".stripMargin,
      "name.xml" ->
        """<entityLists>
          |  <title>Names</title>
          |  <listPlace n="places"><title>Places</title></listPlace>
          |</entityLists>
          |""".stripMargin,
      "name/Riga.xml" ->
        """<place>
          |  <placeName>Riga</placeName>
          |  <location><geo>56.94750 24.10694</geo></location>
          |</place>
          |""".stripMargin,
      "map.html" -> choiceHtml
    )): target =>
      assertAbsorbedChoice(target, "map.html", "<svg")
  }

  test("a choice in absorbed multi-list prose shows expansions") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "name.xml" ->
        """<entityLists>
          |  <title>Names</title>
          |  <listPerson n="people"><title>People</title></listPerson>
          |  <listPlace n="places"><title>Places</title></listPlace>
          |</entityLists>
          |""".stripMargin,
      "name/Ann.xml" ->
        """<person>
          |  <persName>Ann</persName>
          |</person>
          |""".stripMargin,
      "name/Riga.xml" ->
        """<place>
          |  <placeName>Riga</placeName>
          |</place>
          |""".stripMargin,
      "name/places.html" -> choiceHtml
    )): target =>
      val page: String = readerHtml(target, "name/places.html")
      assert(page.contains("Riga"), page)
      assert(page.contains("ChoiceMarker"), page)
      assertExpansions(page)
      val home: String = readerHtml(target, "index.html")
      assert(!home.contains("ChoiceMarker"), home)
      assertExpansions(home)
  }

  test("a choice in inline list prose shows expansions") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "lists.xml" ->
        """<entityLists>
          |  <title>Catalog</title>
          |  <listPlace n="cities"><title>Cities</title></listPlace>
          |</entityLists>
          |""".stripMargin,
      "lists/Riga.xml" ->
        """<place>
          |  <placeName>Riga</placeName>
          |</place>
          |""".stripMargin,
      "lists/cities.html" -> choiceHtml
    )): target =>
      assert(!File(target, "lists/cities.html").exists)
      val page: String = readerHtml(target, "lists/index.html")
      assert(page.contains("Riga"), page)
      assert(page.contains("ChoiceMarker"), page)
      assertExpansions(page)
      val home: String = readerHtml(target, "index.html")
      assert(!home.contains("ChoiceMarker"), home)
      assertExpansions(home)
  }

  test("a choice in a collection abstract shows expansions") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "col.xml" ->
        """<collection n="1" alias="col">
          |  <title>Case</title>
          |  <abstract><p><choice><abbr>W</abbr><expan>ChoiceMarker</expan></choice></p></abstract>
          |</collection>
          |""".stripMargin,
      "col/000.xml" -> choiceTei("hello")
    )): target =>
      val index: String = readerHtml(target, "col/index.html")
      assert(index.contains("ChoiceMarker"), index)
      val home: String = readerHtml(target, "index.html")
      assert(!home.contains("ChoiceMarker"), home)
      assertExpansions(home)
      assertExpansions(index)
  }

  test("a choice in a collection document abstract shows expansions") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "col.xml" ->
        """<collection n="1" alias="col">
          |  <title>Case</title>
          |</collection>
          |""".stripMargin,
      "col/000.xml" -> headerChoiceTei
    )): target =>
      val doc: String = readerHtml(target, "col/000.html")
      assert(doc.contains("hello"), doc)
      assert(doc.contains("ChoiceMarker"), doc)
      assertExpansions(doc)
      val home: String = readerHtml(target, "index.html")
      assert(!home.contains("ChoiceMarker"), home)
      assertExpansions(home)
      assertExpansions(readerHtml(target, "col/index.html"))
  }

  test("a choice only in a collection encodingDesc does not show expansions") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "col.xml" ->
        """<collection n="1" alias="col">
          |  <title>Case</title>
          |</collection>
          |""".stripMargin,
      "col/000.xml" ->
        """<TEI>
          |  <teiHeader>
          |    <fileDesc><titleStmt><title>t</title></titleStmt></fileDesc>
          |    <encodingDesc>
          |      <p><choice><abbr>W</abbr><expan>ChoiceMarker</expan></choice></p>
          |    </encodingDesc>
          |  </teiHeader>
          |  <text><body><p>hello</p></body></text>
          |</TEI>
          |""".stripMargin
    )): target =>
      val doc: String = readerHtml(target, "col/000.html")
      assert(doc.contains("hello"), doc)
      assert(!doc.contains("ChoiceMarker"), doc)
      assertNoExpansions(doc)
      val home: String = readerHtml(target, "index.html")
      assert(!home.contains("ChoiceMarker"), home)
      assertNoExpansions(home)
      val index: String = readerHtml(target, "col/index.html")
      assert(!index.contains("ChoiceMarker"), index)
      assertNoExpansions(index)
  }

  test("a choice only in a note shows expansions on a page without the note") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "doc.xml" -> choiceTei(
        """See <note place="end"><choice><abbr>W</abbr><expan>ChoiceMarker</expan></choice></note>"""
      )
    )): target =>
      val doc: String = readerHtml(target, "doc.html")
      assert(doc.contains("ChoiceMarker"), doc)
      val home: String = readerHtml(target, "index.html")
      assert(!home.contains("ChoiceMarker"), home)
      assertExpansions(home)
  }

  test("an [.add] only in a note shows Additions on a page without the note") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "marked.adoc" -> "See footnote:[ [.add]#added words# ].\n"
    )): target =>
      val marked: String = readerHtml(target, "marked.html")
      assert(marked.contains("added words"), marked)
      val home: String = readerHtml(target, "index.html")
      assert(!home.contains("added words"), home)
      assert(home.contains("Additions"), home)
      assert(home.contains("""name="apparatus-add" value="distinct" checked="checked""""), home)
      assert(htmlOpen(home).contains("""data-apparatus-kinds="add""""), htmlOpen(home))
  }

  test("a bibliography link only in a note shows the terms row on a page without the note") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "note.adoc" ->
        """See footnote:[<<knuth-book>>].

          |[bibliography]
          |* [[[knuth-book]]] Knuth, Donald E. The Art of Computer Programming. 1968.
          |""".stripMargin
    )): target =>
      val note: String = readerHtml(target, "note.html")
      assert(note.contains("knuth-book"), note)
      val home: String = readerHtml(target, "index.html")
      assert(!home.contains("knuth-book"), home)
      assert(home.contains("""id="setting-glossary-expand""""), home)
  }

  test("a choice in a standalone TEI teiHeader shows expansions") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "doc.xml" -> headerChoiceTei
    )): target =>
      val doc: String = readerHtml(target, "doc.html")
      assert(doc.contains("<choice>"), doc)
      assert(doc.contains("ChoiceMarker"), doc)
      assertExpansions(doc)
      val home: String = readerHtml(target, "index.html")
      assert(!home.contains("ChoiceMarker"), home)
      assertExpansions(home)
  }

  test("cite:[key] with no glossary and no bibliography link has no terms row") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "cite.adoc" ->
        """cite:[knuth79]

          |bibliography::[]
          |""".stripMargin
    )): target =>
      val cite: String = readerHtml(target, "cite.html")
      assert(cite.contains("knuth79"), cite)
      assert(!cite.contains("""id="setting-glossary-expand""""), cite)
      assert(!readerHtml(target, "index.html").contains("""id="setting-glossary-expand""""))
  }

  test("a glossary list with no refs still has the terms row") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "gloss.md" ->
        """posuk
          |: a verse
          |
          |{:.glossary}
          |""".stripMargin
    )): target =>
      val gloss: String = readerHtml(target, "gloss.html")
      assert(gloss.contains("posuk"), gloss)
      assert(!tagAt(gloss, """id="setting-glossary-expand"""").contains("checked"), gloss)
      val home: String = readerHtml(target, "index.html")
      assert(!home.contains("posuk"), home)
      assert(home.contains("""id="setting-glossary-expand""""), home)
      assert(!tagAt(home, """id="setting-glossary-expand"""").contains("checked"), home)
      assertNoExpansions(home)
  }

  test("a translator, author, addressee, or transcriber cell sets choice and apparatus") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "col.xml" ->
        """<collection n="1" alias="col">
          |  <title>Case</title>
          |</collection>
          |""".stripMargin,
      "col/000.xml" ->
        """<TEI>
          |  <teiHeader>
          |    <fileDesc><titleStmt>
          |      <title>t</title>
          |      <author><choice><abbr>W</abbr><expan>ChoiceMarker</expan></choice></author>
          |      <editor role="transcriber"><span data-apparatus="del">gone</span></editor>
          |      <editor role="translator"><span data-apparatus="add">added</span></editor>
          |    </titleStmt></fileDesc>
          |    <profileDesc>
          |      <correspDesc><correspAction type="received">
          |        <persName><span data-apparatus="see">src</span></persName>
          |      </correspAction></correspDesc>
          |    </profileDesc>
          |  </teiHeader>
          |  <text><body><p>hello</p></body></text>
          |</TEI>
          |""".stripMargin
    )): target =>
      val doc: String = readerHtml(target, "col/000.html")
      assert(doc.contains("hello"), doc)
      val home: String = readerHtml(target, "index.html")
      assertExpansions(home)
      assert(home.contains("""name="apparatus-add""""), home)
      assert(home.contains("""name="apparatus-del""""), home)
      assert(home.contains("""name="apparatus-see""""), home)
  }

  test("a choice in a store title or body sets choice and apparatus") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "shelf.xml" ->
        """<store n="shelf">
          |  <title><choice><abbr>W</abbr><expan>ChoiceMarker</expan></choice></title>
          |  <body><p><span data-apparatus="add">added words</span></p></body>
          |</store>
          |""".stripMargin
    )): target =>
      val home: String = readerHtml(target, "index.html")
      assertExpansions(home)
      assert(home.contains("""name="apparatus-add""""), home)
      assert(!home.contains("""name="apparatus-del""""), home)
      assert(!home.contains("""name="apparatus-see""""), home)
  }

  test("a fragment that is both a gloss id and a bibliography id does not count as a citation") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "both.html" ->
        """<p><a href="#shared">shared</a></p>
          |<div class="glossary-item" id="shared"><dt>shared</dt><dd>gloss text</dd></div>
          |<div class="bibliography-item" id="shared"><p>Book text.</p></div>
          |""".stripMargin
    )): target =>
      val page: String = readerHtml(target, "both.html")
      assert(page.contains("gloss text"), page)
      assert(page.contains("Book text."), page)
      assert(page.contains("glossary-ref"), page)
      assert(!page.contains("citation-ref"), page)
      assert(page.contains("""id="setting-glossary-expand""""), page)
      val home: String = readerHtml(target, "index.html")
      assert(home.contains("""id="setting-glossary-expand""""), home)
      assertNoExpansions(home)
  }

  test("a transclusion that exists only in a footnote does not turn transclusions on") {
    withReaderSite(rootStore(Map(
      "archive-years.html" ->
        """<p>See<span class="footnote-link" footnote-correlation-id="only"></span>.</p>
          |<span class="footnote" footnote-correlation-id="only"><a class="wiki-link transclude" href="archive/rgada/900">![[archive/rgada/900]]</a></span>
          |""".stripMargin
    ))): target =>
      val years: String = readerHtml(target, "archive-years.html")
      assert(years.contains("""class="year-index""""), years)
      assert(years.contains("transclude"), years)
      assert(years.contains("archive/rgada/900"), years)
      assert(!years.contains("""id="setting-transclusion-clean""""), years)
      val home: String = readerHtml(target, "index.html")
      assert(!home.contains("""id="setting-transclusion-clean""""), home)
  }

  test("a relative link off inline-list prose resolves from the catalog") {
    withReaderSite(Map(
      "_site_config.yml" -> readerConfig,
      "index.md" -> "Home.\n",
      "lists.xml" ->
        """<entityLists>
          |  <title>Catalog</title>
          |  <listPlace n="cities"><title>Cities</title></listPlace>
          |</entityLists>
          |""".stripMargin,
      "lists/Riga.xml" ->
        """<place>
          |  <placeName>Riga</placeName>
          |</place>
          |""".stripMargin,
      "lists/cities.html" ->
        """<p><a href="index.html#knuth">Knuth</a></p>
          |<div class="bibliography-item" id="knuth"><p>The Art of Computer Programming.</p></div>
          |""".stripMargin
    )): target =>
      assert(!File(target, "lists/cities.html").exists)
      val page: String = readerHtml(target, "lists/index.html")
      assert(page.contains("Riga"), page)
      assert(page.contains("The Art of Computer Programming."), page)
      assert(page.contains("citation-ref"), page)
      assert(!page.contains("glossary-ref"), page)
      assert(page.contains("""id="setting-glossary-expand""""), page)
      val home: String = readerHtml(target, "index.html")
      assert(home.contains("""id="setting-glossary-expand""""), home)
  }

  test("favicon.ico is an icon link on the home page") {
    TempSite.withSite(Map(
      "_site_config.yml" -> (readerConfig + "favicon: favicon.ico\n"),
      "index.md" -> "Home.\n"
    )): (built, _) =>
      val home: String = TempSite.htmlRaw(built.targetDirectory, "index.html")
      assert(home.contains("""<link rel="icon" href="/favicon.ico" type="image/x-icon"/>"""), home)
  }

  test("a bad favicon throws from the Site constructor") {
    val error: IllegalArgumentException = intercept[IllegalArgumentException]:
      TempSite.withDirectory(Map(
        "_site_config.yml" -> (readerConfig + "favicon: notes.txt\n")
      ))((_, _, _) => ())
    assert(error.getMessage.contains("favicon is not an image: notes.txt"), error.getMessage)
  }
