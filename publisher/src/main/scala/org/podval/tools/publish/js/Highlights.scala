package org.podval.tools.publish.js

import org.podval.tools.publish.markup.LanguageClass
import org.podval.xml.Xml
import org.podval.xml.dsl.{*, given}
import java.util.Locale

final class Highlights(languages: Set[String]) extends JSLibrary:
  val version: String = "11.11.1"

  /** Light theme until the head script enables `dark` when the resolved scheme is dark. */
  override def styleLinks: List[Xml.Element] =
    List(
      link(
        rel := "stylesheet",
        href := s"$cdn/styles/default.min.css",
        attr(Highlights.themeAttribute) := "light"
      ),
      link(
        rel := "stylesheet",
        href := s"$cdn/styles/dark.min.css",
        attr(Highlights.themeAttribute) := Highlights.dark,
        attr("media") := Highlights.mediaNotAll
      )
    )

  override def imports: List[String] = List("highlight.min.js") ++ languages
    .flatMap(Highlights.languageFile)
    .toList
    .sorted
    .map(language => s"languages/$language.min.js")

  override val inlineJs: Some[String] = Some("hljs.highlightAll();")

  override def cdn: String = cdn(
    s"${JSLibrary.cloudFlare}highlight.js/$version",
    s"${JSLibrary.jsDelivr}@highlightjs/cdn-assets@$version"
  )

object Highlights:
  val themeAttribute: String = "data-hljs-theme"
  val dark: String = "dark"
  val mediaNotAll: String = "not all"

  /**
   * Map a fenced-code language tag to the highlight.js language file name.
   * Returns None when there is no grammar to load (unknown or handled elsewhere).
   */
  private def languageFile(language: String): Option[String] =
    val name: String = language.toLowerCase(Locale.ROOT)
    Option.when(!unsupported.contains(name))(aliases.getOrElse(name, name))

  /** Languages this page does not send to highlight.js. `MarkupPage` subtracts this set. */
  val notHighlighted: Set[String] = Set(
    LanguageClass.mermaid,  // rendered by Pele, not highlight.js
    LanguageClass.query,    // replaced with search results
    LanguageClass.tasks     // replaced with a task list
  )

  // No CDN grammar (or handled by another library).
  private val unsupported: Set[String] = notHighlighted + "liquid" // not in highlight.js

  private val aliases: Map[String, String] = Map(
    "html" -> "xml",
    "xhtml" -> "xml",
    "svg" -> "xml",
    "rss" -> "xml",
    "text" -> "plaintext",
    "txt" -> "plaintext",
    "plain" -> "plaintext",
    "md" -> "markdown",
    "mkd" -> "markdown",
    "js" -> "javascript",
    "jsx" -> "javascript",
    "mjs" -> "javascript",
    "cjs" -> "javascript",
    "ts" -> "typescript",
    "tsx" -> "typescript",
    "yml" -> "yaml",
    "sh" -> "bash",
    "zsh" -> "bash",
    "shell" -> "bash",
    "rb" -> "ruby",
    "py" -> "python",
    "rs" -> "rust",
    "c++" -> "cpp",
    "h" -> "c",
    "hpp" -> "cpp",
    "cs" -> "csharp",
    "c#" -> "csharp",
    "kt" -> "kotlin",
    "fs" -> "fsharp",
    "docker" -> "dockerfile",
    "obj-c" -> "objectivec",
    "objc" -> "objectivec",
    "ps" -> "powershell",
    "ps1" -> "powershell"
  )
