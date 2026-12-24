package org.podval.tools.publish.markup

import org.podval.xml.{HtmlXmlWriterConfig, Xml, XmlParser, XmlElement}
import org.scalatest.funsuite.AnyFunSuite
import zio.blocks.chunk.Chunk
import java.io.File

final class GlossarySpec extends AnyFunSuite:
  private def parse(input: String): Xml.Element =
    XmlParser.parseXmlOrThrow(input)

  private def fromAsciiDoc(source: String): Xml.Element =
    AsciiDocMarkup.cleanup(
      AsciiDocMarkup.parseOrThrow(source, File("snippet.adoc").getAbsoluteFile)
    )

  private def fromMarkdown(source: String): Xml.Element =
    MarkdownMarkup.convert(MarkdownMarkup.parseOrThrow(source, File("t.md")))

  private def fromDocBook(source: String): Xml.Element =
    DocBookMarkup.process(parse(source), PageErrorReporter.Silent).body

  private def render(element: Xml.Element): String =
    HtmlXmlWriterConfig.render(element)

  private def definitionText(defs: Map[String, Xml.Nodes], id: String): String =
    Xml.toString(defs(id)).trim

  test("definitions are taken from glossary-item dd, not empty or non-glossary lists") {
    val xml: Xml.Element = parse(
      """<div>
        |<div class="glossary">
        |<dl>
        |<div class="glossary-item" id="posuk"><dt>posuk</dt><dd>verse</dd></div>
        |<div class="glossary-item" id="akdamus"><dt>akdamus</dt></div>
        |<div class="glossary-item" id="rasha"><dt>rasha</dt><dd>sinner</dd></div>
        |</dl>
        |</div>
        |<dl>
        |<dt>CPU</dt><dd>processor</dd>
        |</dl>
        |</div>
        |""".stripMargin
    )
    val defs: Map[String, Xml.Nodes] = Glossary.definitions(xml)
    assert(defs.keySet == Set("posuk", "rasha"))
    assert(definitionText(defs, "posuk") == "verse")
    assert(definitionText(defs, "rasha") == "sinner")
  }

  test("definitions see dd wrapped in a dl inside the glossary-item") {
    val xml: Xml.Element = parse(
      """<div class="glossary-item" id="html-term"><dl><dt>html-term</dt><dd>defined in HTML</dd></dl></div>"""
    )
    val defs: Map[String, Xml.Nodes] = Glossary.definitions(xml)
    assert(defs.keySet == Set("html-term"))
    assert(definitionText(defs, "html-term") == "defined in HTML")
  }

  test("definitions are collected from every glossary-item, including across lists") {
    val xml: Xml.Element = parse(
      """<div>
        |<div class="glossary">
        |<dl>
        |<div class="glossary-item" id="posuk"><dt>posuk</dt><dd>verse</dd></div>
        |</dl>
        |</div>
        |<div class="glossary">
        |<dl>
        |<div class="glossary-item" id="mud"><dt>mud</dt><dd>wet dirt</dd></div>
        |<div class="glossary-item" id="rain"><dt>rain</dt><dd>water</dd></div>
        |</dl>
        |</div>
        |</div>
        |""".stripMargin
    )
    val defs: Map[String, Xml.Nodes] = Glossary.definitions(xml)
    assert(defs.keySet == Set("posuk", "mud", "rain"))
    assert(definitionText(defs, "posuk") == "verse")
    assert(definitionText(defs, "mud") == "wet dirt")
    assert(definitionText(defs, "rain") == "water")
  }

  test("AsciiDoc with several [glossary] dlists yields definitions from each") {
    val xml: Xml.Element = fromAsciiDoc(
      """See <<posuk>>, <<rasha>>, <<cpu>>, <<mud>>, <<term-a>>, and <<term-b>>.
        |
        |== Hebrew terms
        |
        |[glossary]
        |[[posuk]]posuk:: verse
        |[[akdamus]]akdamus::
        |[[rasha]]rasha:: sinner
        |[[kept]]wet cold:: authored wins
        |loose earth:: the slug
        |
        |== Computer terms
        |
        |[[cpu]]CPU:: processor
        |
        |== Dirt
        |
        |[glossary]
        |[[mud]]mud:: wet, cold dirt
        |[[rain]]rain:: water falling from the sky
        |
        |[glossary]
        |== Official glossary section
        |
        |[glossary]
        |[[term-a]]term-a:: definition a
        |
        |//-
        |
        |[glossary]
        |[[term-b]]term-b:: definition b
        |""".stripMargin
    )
    val defs: Map[String, Xml.Nodes] = Glossary.definitions(xml)
    assert(defs.keySet == Set("posuk", "rasha", "kept", "loose-earth", "mud", "rain", "term-a", "term-b"))
    assert(definitionText(defs, "posuk") == "verse")
    assert(definitionText(defs, "rasha") == "sinner")
    assert(definitionText(defs, "kept") == "authored wins")
    assert(definitionText(defs, "loose-earth") == "the slug")
    assert(definitionText(defs, "mud") == "wet, cold dirt")
    assert(definitionText(defs, "rain") == "water falling from the sky")
    assert(definitionText(defs, "term-a") == "definition a")
    assert(definitionText(defs, "term-b") == "definition b")
    val glossaryLists = xml.gather( element =>
      Option.when(Glossary.isList(element))(element)
    )
    assert(glossaryLists.size == 4)
    val glossaryItems = xml.gather( element =>
      Option.when(Glossary.isItem(element))(element.getId)
    ).flatten
    assert(
      glossaryItems.toSet ==
        Set("posuk", "akdamus", "rasha", "kept", "loose-earth", "mud", "rain", "term-a", "term-b")
    )
  }

  test("Markdown {:.glossary} IAL marks the preceding dl; unmarked lists are left alone") {
    val xml: Xml.Element = MarkdownMarkup.convert(parse(
      """<div>
        |<dl>
        |<dt>posuk</dt>
        |<dd><p>verse</p></dd>
        |</dl>
        |<p>{:.glossary}</p>
        |<dl>
        |<dt>CPU</dt>
        |<dd><p>processor</p></dd>
        |</dl>
        |</div>
        |""".stripMargin
    ))
    val rendered: String = render(xml)
    assert(rendered.contains("""class="glossary-item""""))
    assert(rendered.contains("""id="posuk""""))
    assert(!rendered.contains("dlist-item"))
    assert(!rendered.contains("{:.glossary}"))
    val defs: Map[String, Xml.Nodes] = Glossary.definitions(xml)
    assert(defs.keySet == Set("posuk"))
    assert(definitionText(defs, "posuk") == "verse")
    assert(!defs.contains("CPU"))
  }

  test("Markdown dl with class glossary is converted without an IAL") {
    val xml: Xml.Element = MarkdownMarkup.convert(parse(
      """<div>
        |<dl class="glossary">
        |<dt>mud</dt>
        |<dd>wet dirt</dd>
        |</dl>
        |</div>
        |""".stripMargin
    ))
    val defs: Map[String, Xml.Nodes] = Glossary.definitions(xml)
    assert(defs.keySet == Set("mud"))
    assert(definitionText(defs, "mud") == "wet dirt")
    assert(Glossary.isList(xml.childElements.find(_.isElement(XmlElement.Dl)).get))
  }

  test("Markdown term text with spaces becomes a hyphenated id") {
    val xml: Xml.Element = fromMarkdown(
      """Alter Rebbe
        |: the first Lubavitcher Rebbe
        |
        |{:.glossary}
        |""".stripMargin
    )
    val defs: Map[String, Xml.Nodes] = Glossary.definitions(xml)
    assert(defs.keySet == Set("Alter-Rebbe"), render(xml))
    assert(definitionText(defs, "Alter-Rebbe") == "the first Lubavitcher Rebbe")
  }

  test("Markdown dt id wins over the term-text slug") {
    val xml: Xml.Element = MarkdownMarkup.convert(parse(
      """<div>
        |<dl>
        |<dt id="custom">Alter Rebbe</dt>
        |<dd><p>the first Lubavitcher Rebbe</p></dd>
        |</dl>
        |<p>{: .glossary }</p>
        |</div>
        |""".stripMargin
    ))
    val defs: Map[String, Xml.Nodes] = Glossary.definitions(xml)
    assert(defs.keySet == Set("custom"))
    assert(definitionText(defs, "custom") == "the first Lubavitcher Rebbe")
    val term: Xml.Element = xml.gather(el => Option.when(el.isNamed("dt"))(el)).head
    assert(term.getId.isEmpty, render(xml))
    assert(!render(xml).contains("""id="""""), render(xml))
  }

  test("Markdown with several {:.glossary} lists yields definitions from each") {
    val xml: Xml.Element = fromMarkdown(
      """See [[#posuk]] and [mud](#mud).
        |
        |posuk
        |: verse
        |
        |rasha
        |: sinner
        |
        |{:.glossary}
        |
        |CPU
        |: processor
        |
        |## Dirt
        |
        |mud
        |: wet, cold dirt
        |
        |rain
        |: water falling from the sky
        |
        |{:.glossary}
        |""".stripMargin
    )
    val defs: Map[String, Xml.Nodes] = Glossary.definitions(xml)
    assert(defs.keySet == Set("posuk", "rasha", "mud", "rain"))
    assert(definitionText(defs, "posuk") == "verse")
    assert(definitionText(defs, "rasha") == "sinner")
    assert(definitionText(defs, "mud") == "wet, cold dirt")
    assert(definitionText(defs, "rain") == "water falling from the sky")
    val glossaryLists = xml.gather( element =>
      Option.when(Glossary.isList(element))(element)
    )
    assert(glossaryLists.size == 2)
    val rendered: String = render(xml)
    assert(!rendered.contains("dlist-item"))
    assert(!rendered.contains("{:.glossary}"))
    assert(rendered.contains("<dt>CPU</dt>"))
  }

  test("attachTip wraps the link and tip as siblings") {
    val link: Xml.Element = Xml
      .element(XmlElement.A)
      .setId("src")
      .setHref("#posuk")
      .setText("posuk")
    val withTip: Xml.Element = Glossary.tip.attachTip(link, Chunk(Xml.text("verse")))
    val rendered: String = render(withTip).replaceAll("\\s+", " ").replace("= ", "=")
    assert(Glossary.tip.isRef(withTip))
    assert(rendered.contains("""class="glossary-ref""""))
    assert(rendered.contains("""class="glossary-tip""""))
    assert(rendered.contains("""id="src-tip""""))
    assert(rendered.contains("""aria-describedby="src-tip""""))
    assert(rendered.contains("""role="tooltip""""))
    assert(rendered.contains(">posuk</a>"))
    assert(rendered.contains("verse"))
    assert(!rendered.contains("<a href=\"#posuk\">posuk<span"))
  }

  test("DocBook glosslist becomes glossary IR; variablelist is not a glossary") {
    val xml: Xml.Element = fromDocBook(
      """<article>
        |<para>See <link linkend="posuk">posuk</link>.</para>
        |<glosslist>
        |  <glossentry xml:id="posuk"><glossterm>posuk</glossterm><glossdef><para>verse</para></glossdef></glossentry>
        |  <glossentry><glossterm>mud</glossterm><glossdef><para>wet dirt</para></glossdef></glossentry>
        |</glosslist>
        |<variablelist>
        |  <varlistentry><term>alpha</term><listitem><para>first</para></listitem></varlistentry>
        |</variablelist>
        |</article>""".stripMargin
    )
    val dumped: String = render(xml)
    val defs: Map[String, Xml.Nodes] = Glossary.definitions(xml)
    assert(defs.keySet == Set("posuk", "mud"), dumped)
    assert(definitionText(defs, "posuk").contains("verse"))
    assert(xml.gather(el => Option.when(Glossary.isList(el))(el)).size == 1, dumped)
    assert(dumped.contains("alpha"), dumped)
    assert(!dumped.contains("db-class"), dumped)
  }

  test("duplicate generated glossary ids get a numeric suffix") {
    val lists: Xml.Element = MarkdownMarkup.process(
      MarkdownMarkup.parseOrThrow(
        """term
          |: first
          |
          |{:.glossary}
          |
          |term
          |: second
          |
          |{:.glossary}
          |""".stripMargin,
        File("t.md")
      ),
      PageErrorReporter.Silent
    ).body
    val uniqued: Xml.Element = GeneratedIds.uniquify(lists, PageErrorReporter.Silent)
    val ids: Seq[String] = uniqued.gather(el =>
      Option.when(Glossary.isItem(el))(el.getId.getOrElse(""))
    ).toSeq
    assert(ids == Seq("term", "term-2"), s"$ids ${render(uniqued)}")
  }
