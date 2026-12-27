package org.podval.tools.publish.js

import org.podval.tools.publish.markup.LanguageClass
import org.podval.tools.publish.page.EmbeddedAsset
import org.scalatest.funsuite.AnyFunSuite
import scala.util.Using
import java.nio.charset.StandardCharsets

final class JsSpec extends AnyFunSuite:
  test("MathJax keeps processEscapes and does not enable single-dollar inline delimiters") {
    val config: String = MathJax.inlineJs.get
    assert(config.contains("processEscapes: true"), config)
    assert(!config.contains("inlineMath"), config)
    assert(!config.contains("$"), config)
    assert(MathJax.inlineBeforeImports)
  }

  test("join keeps one slash for an empty CDN, a trailing slash, a leading slash, and both") {
    assert(JSLibrary.join("", "assets/app.js") == "/assets/app.js")
    assert(JSLibrary.join("", "/assets/app.js") == "/assets/app.js")
    assert(JSLibrary.join("https://cdn.example/lib/", "app.js") == "https://cdn.example/lib/app.js")
    assert(JSLibrary.join("https://cdn.example/lib", "/app.js") == "https://cdn.example/lib/app.js")
    assert(JSLibrary.join("https://cdn.example/lib/", "/app.js") == "https://cdn.example/lib/app.js")
  }

  test("analytics query encodes the id and the inline script quotes it") {
    val plain: GoogleAnalytics = new GoogleAnalytics("G-XXXX")
    assert(plain.imports == List("js?id=G-XXXX"))
    assert(plain.inlineJs.get.contains(Js.quote("G-XXXX")))
    val spaced: GoogleAnalytics = new GoogleAnalytics("G X&y")
    assert(spaced.imports == List("js?id=G+X%26y"))
    assert(spaced.inlineJs.get.contains(Js.quote("G X&y")))
    assert(!spaced.imports.head.contains(" "))
  }

  test("quote wraps the value in double quotes") {
    assert(Js.quote("G-XXXX") == "\"G-XXXX\"")
    assert(Js.quote("https://cdn.example/x.mjs") == "\"https://cdn.example/x.mjs\"")
  }

  test("local script and css paths are in the embedded resource list") {
    val published: List[String] = EmbeddedAsset.resourcesList.map(_.toString)
    List(
      CitationCopy.scriptPath,
      FacsimileAside.scriptPath,
      Search.scriptPath,
      Cytoscape.scriptPath,
      GraphCss.stylesheet.get,
      FacsimileCss.stylesheet.get,
      SearchCss.stylesheet.get
    ).foreach(path => assert(published.contains(path), path))
    (EmbeddedAsset.importedStyleSheets :+ "style").foreach: name =>
      assert(published.contains(s"/assets/css/$name.css"), name)
  }

  test("mermaid class and highlight theme tokens have one spelling") {
    assert(LanguageClass.prefix == "language")
    assert(LanguageClass.mermaid == "mermaid")
    assert(LanguageClass.mermaidClass == "language-mermaid")
    assert(Pele.inlineJs.get.contains(s"code.${LanguageClass.mermaidClass}"))
    val path: String = "/org/podval/tools/publish/site/siteSettings.js"
    val stream = getClass.getResourceAsStream(path)
    assert(stream != null, s"missing classpath resource $path")
    val script: String =
      Using.resource(stream)(in => new String(in.readAllBytes(), StandardCharsets.UTF_8))
    assert(script.contains(Highlights.themeAttribute))
    assert(script.contains("""getAttribute("data-hljs-dark")"""))
    assert(script.contains("""getAttribute("data-hljs-media-off")"""))
    assert(script.contains("decodeURIComponent"))
    assert(script.contains("document.getElementById(id)"))
    assert(!script.contains("querySelector(decodeURI(window.location.hash))"))
    assert(script.contains("beforeprint"))
    assert(script.contains("afterprint"))
    assert(script.contains("expandPrintDetails"))
    assert(script.contains("restorePrintDetails"))
    assert(script.contains("clampVisibleTips"))
    assert(script.contains("getBoundingClientRect"))
    assert(script.contains("translateX("))
    assert(!script.contains("tip.style.left = dx"))
    assert(script.contains(".footnote-tip"))
    assert(script.contains(".date-tip"))
    assert(script.contains("overflowX"))
    val printPath: String = "/org/podval/tools/publish/page/print-details.js"
    val printStream = getClass.getResourceAsStream(printPath)
    assert(printStream != null, s"missing classpath resource $printPath")
    val printScript: String =
      Using.resource(printStream)(in => new String(in.readAllBytes(), StandardCharsets.UTF_8))
    assert(printScript.contains("details.admonition"))
    assert(printScript.contains(".year-index details"))
    assert(printScript.contains("details.collection-gap"))
    assert(!printScript.contains("backlinks"))
    assert(!printScript.contains("site-settings"))
    val tocPath: String = "/org/podval/tools/publish/page/fill-toc-page-numbers.js"
    val tocStream = getClass.getResourceAsStream(tocPath)
    assert(tocStream != null, s"missing classpath resource $tocPath")
    val tocScript: String =
      Using.resource(tocStream)(in => new String(in.readAllBytes(), StandardCharsets.UTF_8))
    assert(tocScript.contains("decodeURIComponent"))
    assert(tocScript.contains("catch"))
    assert(tocScript.contains("pageEl.textContent = ''"))
  }

  test("quote escapes quotes, ampersand, angle brackets, and controls") {
    val s: String = "\"'\\\n\r\t<>&\u2028\u2029\u0001\b\f"
    assert(
      Js.quote(s) ==
        "\"\\\"\\'\\\\\\n\\r\\t\\u003c\\u003e\\u0026\\u2028\\u2029\\u0001\\u0008\\u000c\""
    )
  }
