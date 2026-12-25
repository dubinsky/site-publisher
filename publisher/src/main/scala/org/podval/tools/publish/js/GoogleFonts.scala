package org.podval.tools.publish.js

import org.podval.xml.Xml
import org.podval.xml.dsl.{*, given}

/** The families `--base-font-family` and `--code-font-family` in `tokens.css` name first.
  * Loaded from `<head>`, not CSS `@import`, so discovery does not wait for the stylesheet chain. */
object GoogleFonts:
  val stylesheetUrl: String =
    "https://fonts.googleapis.com/css2?family=Noto+Serif:ital,wght@0,400;0,700;1,400;1,700" +
      "&family=Noto+Serif+Hebrew:wght@400;700&family=Roboto+Mono:wght@400;700&display=swap"

  val stylesHost: String = "https://fonts.googleapis.com"
  val filesHost: String = "https://fonts.gstatic.com"

  def links: List[Xml.Element] = List(
    link(rel := "preconnect", href := stylesHost),
    link(rel := "preconnect", href := filesHost, attr("crossorigin") := "anonymous"),
    link(rel := "stylesheet", href := stylesheetUrl)
  )
