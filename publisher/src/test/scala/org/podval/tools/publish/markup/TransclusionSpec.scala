package org.podval.tools.publish.markup

import org.podval.tools.publish.TempSite
import org.podval.tools.publish.site.{Site, TransclusionEdge}
import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import java.io.File

final class TransclusionSpec extends AnyFunSuite:
  private def html(target: File, relative: String): String = TempSite.html(target, relative)

  private def withSite(files: Map[String, String])(body: (Site, File) => Unit): Unit =
    TempSite.withSite(files)(body)

  private val config: String =
    """title: Transclusion Fixture
      |description: transclusion tests
      |domain: transclusion.test
      |author: Test
      |email: test@transclusion.test
      |""".stripMargin

  test("missing fragment is a frozen stub, not a whole-page embed") {
    withSite(Map(
      "_site_config.yml" -> config,
      "index.md" -> "Home.\n",
      "notes.md" ->
        """---
          |title: Notes Title
          |---
          |## Alpha
          |
          |Alpha body.
          |""".stripMargin,
      "host.md" -> "![[notes#NoSuch]]\n"
    )): (_, target) =>
      val host: String = html(target, "host.html")
      assert(host.contains("unresolved-transclusion"), host)
      assert(host.contains("![[notes#NoSuch]]"), host)
      assert(!host.contains("""class="transclusion""""), host)
      assert(!host.contains("Alpha body"), host)
      val errors: String = html(target, "errors.html")
      assert(errors.contains("unresolved transclusion"), errors)
  }

  test("section X via Y of a sibling Z is not a cycle") {
    withSite(Map(
      "_site_config.yml" -> config,
      "index.md" -> "Home.\n",
      "a.md" ->
        """---
          |title: A
          |---
          |## X
          |
          |![[b#Y]]
          |
          |## Z
          |
          |Zee.
          |""".stripMargin,
      "b.md" ->
        """---
          |title: B
          |---
          |## Y
          |
          |![[a#Z]]
          |""".stripMargin
    )): (_, target) =>
      val a: String = html(target, "a.html")
      assert(a.contains("""class="transclusion""""), a)
      assert(a.contains("Zee"), a)
      assert(!a.contains("transclusion-loop"), a)
      val errors: String = html(target, "errors.html")
      assert(!errors.contains("transclusion loop"), errors)
  }

  test("section X via Y back to X is a loop") {
    withSite(Map(
      "_site_config.yml" -> config,
      "index.md" -> "Home.\n",
      "a.md" ->
        """---
          |title: A
          |---
          |## X
          |
          |![[b#Y]]
          |""".stripMargin,
      "b.md" ->
        """---
          |title: B
          |---
          |## Y
          |
          |![[a#X]]
          |""".stripMargin
    )): (_, target) =>
      val a: String = html(target, "a.html")
      assert(a.contains("transclusion-loop"), a)
      val errors: String = html(target, "errors.html")
      assert(errors.contains("transclusion loop"), errors)
  }

  test("transclude stubs are not backlink snippets; target lists Embedded in") {
    withSite(Map(
      "_site_config.yml" -> config,
      "index.md" -> "Home.\n",
      "target.md" ->
        """---
          |title: Target
          |---
          |## Alpha
          |
          |Alpha body.
          |""".stripMargin,
      "host.md" ->
        """---
          |title: Host
          |---
          |![[target#Alpha]]
          |""".stripMargin
    )): (_, target) =>
      val page: String = html(target, "target.html")
      assert(page.contains("Embedded in"), page)
      assert(page.contains("Host"), page)
      assert(!page.contains("![[target"), page)
      val back: Int = page.indexOf("class=\"backlinks\"")
      assert(back < 0, page)
  }

  test("chunk URL extra fragment wins; missing extra fragment is a stub") {
    withSite(Map(
      "_site_config.yml" -> config,
      "index.md" -> "Home.\n",
      "book.md" ->
        """---
          |title: Book
          |chunk: true
          |chunk-depth: 2
          |---
          |Preamble.
          |
          |## Alpha
          |
          |### One
          |
          |One body.
          |""".stripMargin,
      "host.md" ->
        """![[/book/Alpha.html#One]]
          |
          |![[/book/Alpha.html#NoSuch]]
          |""".stripMargin
    )): (_, target) =>
      val host: String = html(target, "host.html")
      assert(host.contains("One body"), host)
      assert(host.contains("unresolved-transclusion"), host)
      assert(host.contains("![[/book/Alpha.html#NoSuch]]"), host)
      val book: String = html(target, "book.html")
      assert(book.contains("Embedded in"), book)
  }

  test("footnotes in a transcluded section are merged into the host") {
    withSite(Map(
      "_site_config.yml" -> config,
      "index.md" -> "Home.\n",
      "target.md" ->
        """---
          |title: Target
          |---
          |## Alpha
          |
          |See this [^n].
          |
          |[^n]: Target note.
          |""".stripMargin,
      "host.md" ->
        """Host [^h].
          |
          |![[target#Alpha]]
          |
          |[^h]: Host note.
          |""".stripMargin
    )): (_, target) =>
      val host: String = html(target, "host.html")
      assert(host.contains("Target note"), host)
      assert(host.contains("Host note"), host)
      assert(host.contains("""class="transclusion""""), host)
      assert(host.contains("""id="_footnote_src_1""""), host)
      assert(host.contains("""id="_footnote_src_2""""), host)
      assert(host.contains("""href="#_footnote_src_1""""), host)
      assert(host.contains("""href="#_footnote_src_2""""), host)
      val copyAt: Int = host.indexOf("""class="transclusion"""")
      assert(copyAt >= 0, host)
      val copyHtml: String = host.substring(copyAt)
      assert(copyHtml.contains("""id="_footnote_src_2""""), copyHtml)
  }

  test("mixed paragraph splits around the aside") {
    withSite(Map(
      "_site_config.yml" -> config,
      "index.md" -> "Home.\n",
      "target.md" ->
        """---
          |title: Target
          |---
          |## Alpha
          |
          |Alpha body.
          |""".stripMargin,
      "host.md" -> "See ![[target#Alpha]] after.\n"
    )): (_, target) =>
      val host: String = html(target, "host.html")
      assert(host.contains("<p>See</p>") || host.contains("<p>See </p>"), host)
      assert(host.contains("""class="transclusion""""), host)
      assert(host.contains("after"), host)
  }

  test("host table and copied table use different _table_k_fn_a ids") {
    withSite(Map(
      "_site_config.yml" -> config,
      "index.md" -> "Home.\n",
      "target.md" ->
        """---
          |title: Target
          |---
          |## Alpha
          |
          || C | [^c] |
          ||---|---|
          || 1 | 2 |
          |
          |[^c]: Copy table note.
          |""".stripMargin,
      "host.md" ->
        """| H | [^h] |
          ||---|---|
          || 1 | 2 |
          |
          |[^h]: Host table note.
          |
          |![[target#Alpha]]
          |""".stripMargin
    )): (_, target) =>
      val host: String = html(target, "host.html")
      assert(host.contains("table-with-notes"), host)
      assert(host.contains("""id="_table_1_fn_a""""), host)
      assert(host.contains("""id="_table_2_fn_a""""), host)
      assert(host.contains("""id="_table_1_fn_src_a""""), host)
      assert(host.contains("""id="_table_2_fn_src_a""""), host)
      assert(host.contains("""href="#_table_1_fn_src_a""""), host)
      assert(host.contains("""href="#_table_2_fn_src_a""""), host)
      assert(host.contains("Host table note"), host)
      assert(host.contains("Copy table note"), host)
      val copyAt: Int = host.indexOf("""class="transclusion"""")
      assert(copyAt >= 0, host)
      val copyHtml: String = host.substring(copyAt)
      assert(copyHtml.contains("""id="_table_2_fn_src_a""""), copyHtml)
      val pageLists: Int = host.split("""class="footnotes"""").length - 1
      assert(pageLists >= 0, host)
      assert(!host.contains("""id="_footnote_1""""), host)
  }

  test("transcluded note-in-note prefixes inner ids on the copy; host inners stay unprefixed") {
    withSite(Map(
      "_site_config.yml" -> config,
      "index.md" -> "Home.\n",
      "target.md" ->
        """---
          |title: Target
          |---
          |## Alpha
          |
          |Copied <span class="footnote-link" footnote-correlation-id="outer"></span><span class="footnote" footnote-correlation-id="outer">wrap <l>line</l> <hi>x</hi><span class="footnote-link" footnote-correlation-id="inner"></span><span class="footnote" footnote-correlation-id="inner">deep inner</span></span>.
          |""".stripMargin,
      "host.md" ->
        """Host <span class="footnote-link" footnote-correlation-id="outer"></span><span class="footnote" footnote-correlation-id="outer">Host outer <span class="footnote-link" footnote-correlation-id="inner"></span><span class="footnote" footnote-correlation-id="inner">Host inner only</span></span>.
          |
          |![[target#Alpha]]
          |""".stripMargin
    )): (_, target) =>
      val host: String = html(target, "host.html")
      assert(host.contains("""class="transclusion""""), host)
      assert(host.contains("""id="_footnote_1""""), host)
      assert(host.contains("""id="_footnote_1_n_a""""), host)
      assert(host.contains("Host inner only"), host)
      assert(host.contains("""id="_footnote_2""""), host)
      assert(host.contains("""id="_footnote_2_n_a""""), host)
      assert(host.contains("deep inner"), host)
      assert(host.contains("nested-footnotes"), host)
      val fn1At: Int = host.indexOf("""id="_footnote_1"""")
      val hostInnerAt: Int = host.indexOf("Host inner only")
      val fn1nAt: Int = host.indexOf("""id="_footnote_1_n_a"""")
      val fn2At: Int = host.indexOf("""id="_footnote_2"""")
      val copyInnerAt: Int = host.indexOf("deep inner")
      val fn2nAt: Int = host.indexOf("""id="_footnote_2_n_a"""")
      assert(fn1At >= 0 && fn1nAt > fn1At && hostInnerAt > fn1At, host)
      assert(fn2At >= 0 && fn2nAt > fn2At && copyInnerAt > fn2At, host)
      assert(!host.contains("""id="_footnote_3""""), host)
      val copyChunk: String =
        if fn2At >= 0 then host.substring(fn2At) else host
      assert(copyChunk.contains("deep inner"), copyChunk)
      assert(copyChunk.contains("nested-footnotes"), copyChunk)
      val hostChunk: String =
        if fn1At >= 0 && fn2At > fn1At then host.substring(fn1At, fn2At) else host
      assert(hostChunk.contains("Host inner only"), hostChunk)
      assert(!hostChunk.contains("deep inner"), hostChunk)
  }

  test("two transcluded copies of an SVG clip path keep separate ids and their own url(#…) references") {
    withSite(Map(
      "_site_config.yml" -> config,
      "index.md" -> "Home.\n",
      "figure.md" ->
        """---
          |title: Figure
          |---
          |## Frame
          |
          |<svg viewBox="0 0 10 10"><defs><clipPath id="frame"><rect width="10" height="10"/></clipPath></defs><g clip-path="url(#frame)"><rect width="20" height="20" fill="url(#other)"/></g></svg>
          |""".stripMargin,
      "host.md" ->
        """![[figure#Frame]]
          |
          |![[figure#Frame]]
          |""".stripMargin
    )): (_, target) =>
      val host: String = html(target, "host.html")
      val ids: Seq[String] = """<clipPath id="([^"]+)"""".r.findAllMatchIn(host).map(_.group(1)).toSeq
      assert(ids.size == 2 && ids.distinct.size == 2, host)
      ids.foreach: id =>
        assert(id.endsWith("-frame") && id != "frame", host)
        assert(host.contains(s"""clip-path="url(#$id)""""), host)
      assert(!host.contains("""clip-path="url(#frame)""""), host)
      assert(host.contains("""fill="url(#other)""""), host)
  }

  test("absorbed year prose transcludes; a footnote does not; the year page is not authored") {
    withSite(Map(
      "_site_config.yml" ->
        """title: Transclusion Fixture
          |description: transclusion tests
          |domain: transclusion.test
          |author: Test
          |email: test@transclusion.test
          |graph:
          |  enabled: true
          |""".stripMargin,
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
          |    <file>case.xml</file>
          |  </by>
          |</store>
          |""".stripMargin,
      "archive/case.xml" ->
        """<collection n="1">
          |  <title>Case</title>
          |</collection>
          |""".stripMargin,
      "archive/case/doc.xml" ->
        """<TEI>
          |  <teiHeader><fileDesc><titleStmt><title>Doc</title></titleStmt></fileDesc></teiHeader>
          |  <text><body><p>doc</p></body></text>
          |</TEI>
          |""".stripMargin,
      "leaf.md" ->
        """---
          |title: Leaf
          |---
          |Leaf body.
          |""".stripMargin,
      "solo.md" ->
        """---
          |title: Solo
          |---
          |Solo body.
          |""".stripMargin,
      "archive-years.md" ->
        """![[leaf]]
          |
          |See [^n].
          |
          |[^n]: ![[solo]]
          |""".stripMargin,
      "host.md" ->
        """---
          |title: Host
          |---
          |![[archive-years]]
          |
          |![[no-such-page]]
          |""".stripMargin
    )): (site, target) =>
      val leaf: String = html(target, "leaf.html")
      val embeddedAt: Int = leaf.indexOf("class=\"embedded-in\"")
      assert(embeddedAt >= 0, leaf)
      assert(leaf.contains("Embedded in"), leaf)
      assert(leaf.substring(embeddedAt).contains("/archive-years.html"), leaf)
      val year: String = html(target, "archive-years.html")
      assert(!year.contains("class=\"embedded-in\""), year)
      assert(!year.contains("Embedded in"), year)
      val edges = site.transclusions.all
      assert(edges.exists(edge =>
        edge.fromPage.publishedPath.toString == "/archive-years.html" &&
          (edge.target match
            case TransclusionEdge.Target.Ok(page, _) =>
              page.publishedPath.toString == "/leaf.html"
            case _ =>
              false)
      ), edges.map(edge => (edge.fromPage.publishedPath, edge.href, edge.target)))
      assert(!edges.exists(edge =>
        edge.href.contains("solo") || (edge.target match
          case TransclusionEdge.Target.Ok(page, _) =>
            page.publishedPath.toString == "/solo.html"
          case _ =>
            false)
      ))
      assert(edges.exists(edge =>
        edge.fromPage.publishedPath.toString == "/host.html" &&
          edge.href == "archive-years" &&
          edge.target == TransclusionEdge.Target.NonAuthored
      ), edges.map(edge => (edge.fromPage.publishedPath, edge.href, edge.target)))
      val dangling: Seq[TransclusionEdge] = edges.filter(edge =>
        edge.fromPage.publishedPath.toString == "/host.html" &&
          edge.href == "no-such-page"
      )
      assert(
        dangling.size == 1 && dangling.head.target == TransclusionEdge.Target.UnresolvedHref,
        edges.map(edge => (edge.fromPage.publishedPath, edge.href, edge.target))
      )
      val graph: String = Files.read(File(target, "graph.json"))
      assert(!graph.contains("archive-years"), graph)
      assert(!graph.contains(""""kind":"transclude""""), graph)
  }

  test("a paragraph id stays on the first split piece only") {
    withSite(Map(
      "_site_config.yml" -> config,
      "index.md" -> "Home.\n",
      "target.md" ->
        """---
          |title: Target
          |---
          |## Alpha
          |
          |Alpha body.
          |""".stripMargin,
      "host.md" -> "See ![[target#Alpha]] after. ^keep\n"
    )): (_, target) =>
      val host: String = html(target, "host.html")
      assert(host.contains("""id="keep""""), host)
      assert(host.indexOf("""id="keep"""") == host.lastIndexOf("""id="keep""""), host)
      val first: Int = host.indexOf("""id="keep"""")
      val afterAt: Int = host.indexOf("after.")
      assert(first >= 0 && first < afterAt, host)
  }

  test("an unresolved link inside a transclusion is marked and reported on the host") {
    withSite(Map(
      "_site_config.yml" -> config,
      "index.md" -> "Home.\n",
      "source.md" ->
        """---
          |title: Source
          |---
          |See [[no-such-page]] and [[gone|Label]].
          |""".stripMargin,
      "host.md" ->
        """---
          |title: Host
          |---
          |![[source]]
          |""".stripMargin
    )): (_, target) =>
      val host: String = html(target, "host.html")
      val copyAt: Int = host.indexOf("""class="transclusion"""")
      assert(copyAt >= 0, host)
      val copyHtml: String = host.substring(copyAt)
      assert(copyHtml.contains("unresolved-link"), copyHtml)
      assert(copyHtml.contains("no-such-page") || copyHtml.contains("[[no-such-page]]"), copyHtml)
      val errors: String = html(target, "errors.html")
      assert(errors.contains("unresolved internal link"), errors)
      assert(errors.contains("no-such-page"), errors)
      assert(errors.contains("gone"), errors)
      assert(errors.contains("host.md"), errors)
  }

  test("a relative markdown link inside a transclusion resolves from the source file") {
    withSite(Map(
      "_site_config.yml" -> config,
      "index.md" -> "Home.\n",
      "sub/source.md" ->
        """---
          |title: Source
          |---
          |See [Other](other.md).
          |""".stripMargin,
      "sub/other.md" ->
        """---
          |title: Other
          |---
          |Other body.
          |""".stripMargin,
      "host.md" ->
        """---
          |title: Host
          |---
          |![[sub/source]]
          |""".stripMargin
    )): (_, target) =>
      val host: String = html(target, "host.html")
      val copyAt: Int = host.indexOf("""class="transclusion"""")
      assert(copyAt >= 0, host)
      val copyHtml: String = host.substring(copyAt)
      assert(copyHtml.contains("""href="/sub/other.html""""), copyHtml)
      assert(!copyHtml.contains("unresolved-link"), copyHtml)
  }

  test("a reused host footnote keeps unique src ids on the host and the copy") {
    withSite(Map(
      "_site_config.yml" -> config,
      "index.md" -> "Home.\n",
      "target.md" ->
        """---
          |title: Target
          |---
          |See [^n] and again [^n].
          |
          |[^n]: Target note.
          |""".stripMargin,
      "host.md" ->
        """Host [^h] and again [^h].
          |
          |![[target]]
          |
          |[^h]: Host note.
          |""".stripMargin
    )): (_, target) =>
      val host: String = html(target, "host.html")
      assert(host.contains("""id="_footnote_src_1""""), host)
      assert(host.contains("""id="_footnote_src_1_2""""), host)
      val copyAt: Int = host.indexOf("""class="transclusion"""")
      assert(copyAt >= 0, host)
      val copyHtml: String = host.substring(copyAt)
      val copyIds: Seq[String] = """id="(_footnote_src_[^"]+)"""".r.findAllMatchIn(copyHtml).map(_.group(1)).toSeq
      assert(copyIds.nonEmpty, copyHtml)
      assert(copyIds.distinct.size == copyIds.size, copyHtml)
  }
