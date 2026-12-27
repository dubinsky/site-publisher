package org.podval.tools.publish.markup

import org.podval.tools.publish.TempSite
import org.podval.tools.publish.page.Page
import org.podval.tools.publish.site.Site
import org.podval.xml.{HtmlXmlWriterConfig, Xml, XmlAttribute, XmlElement}
import org.scalatest.funsuite.AnyFunSuite
import zio.blocks.chunk.Chunk

final class WikiLinkSpec extends AnyFunSuite:
  private def render(element: Xml.Element): String =
    HtmlXmlWriterConfig.render(Xml.element(XmlElement.P).setChildren(Chunk(element)))

  private def embedImage(ref: String, pipe: Option[String]): Xml.Element =
    val syntax: String = pipe.fold(s"![[$ref]]")(label => s"![[$ref|$label]]")
    val target: WikiLink.Target = WikiLink.parseTarget(syntax).get
    val a: Xml.Element = WikiLink.make(target)
    WikiLink.embed(a, ref).get

  test("embed image without size has no width or height") {
    val img: Xml.Element = embedImage("pixel.svg", None)
    val dumped: String = render(img)
    assert(img.isElement(XmlElement.Img), dumped)
    assert(img.get(XmlAttribute.Src).contains("pixel.svg"), dumped)
    assert(img.get("width").isEmpty, dumped)
    assert(img.get("height").isEmpty, dumped)
    assert(img.get(XmlAttribute.Alt).contains("pixel.svg"), dumped)
  }

  test("wiki image alt uses non-size label or basename without Image prefix") {
    val labeled: Xml.Element = embedImage("dir/photo.png", Some("Architecture diagram"))
    assert(labeled.get(XmlAttribute.Alt).contains("Architecture diagram"), render(labeled))

    val sized: Xml.Element = embedImage("dir/photo.png", Some("320x240"))
    assert(sized.get(XmlAttribute.Alt).contains("photo.png"), render(sized))

    val zero: Xml.Element = embedImage("dir/photo.png", Some("0"))
    assert(zero.get(XmlAttribute.Alt).contains("photo.png"), render(zero))

    val bare: Xml.Element = embedImage("dir/photo.png", None)
    assert(bare.get(XmlAttribute.Alt).contains("photo.png"), render(bare))
  }

  test("embed image |WIDTH sets img width") {
    val img: Xml.Element = embedImage("pixel.svg", Some("320"))
    val dumped: String = render(img)
    assert(img.get(XmlAttribute.Src).contains("pixel.svg"), dumped)
    assert(img.get("width").contains("320"), dumped)
    assert(img.get("height").isEmpty, dumped)
  }

  test("embed image |WIDTHxHEIGHT sets img width and height") {
    val img: Xml.Element = embedImage("pixel.svg", Some("320x240"))
    val dumped: String = render(img)
    assert(img.get("width").contains("320"), dumped)
    assert(img.get("height").contains("240"), dumped)
  }

  test("embed image keeps the raw pixel token") {
    val target: WikiLink.Target = WikiLink.parseTarget("![[pixel.svg|320X240]]").get
    assert(target.pixels.map(_.raw).contains("320X240"))
    assert(target.title.isEmpty)
    val made: Xml.Element = WikiLink.make(target)
    assert(made.get("data-wiki-label").contains("320X240"))
    assert(made.get("data-wiki-width").contains("320"))
    assert(made.get("data-wiki-height").contains("240"))
    assert(!made.get("data-wiki-label").exists(_.contains("320x240")))
    assert(made.getText == "![[320X240]]")
    assert(!made.getText.contains("320x240"))
    val img: Xml.Element = WikiLink.embed(made, target.ref).get
    assert(img.get(XmlAttribute.Src).contains("pixel.svg"))
    assert(img.get("width").contains("320"))
    assert(img.get("height").contains("240"))
  }

  test("wiki audio uses controls=controls") {
    val target: WikiLink.Target = WikiLink.parseTarget("![[clip.mp3]]").get
    val audio: Xml.Element = WikiLink.embed(WikiLink.make(target), target.ref).get
    val dumped: String = render(audio)
    assert(audio.get("controls").contains("controls"), dumped)
    assert(!dumped.contains("""controls="true""""), dumped)
  }

  test("wiki embeds of the newer media types pick the matching element") {
    def embedded(ref: String): Xml.Element =
      val target: WikiLink.Target = WikiLink.parseTarget(s"![[$ref]]").get
      WikiLink.embed(WikiLink.make(target), target.ref).get
    assert(embedded("pic.avif").isElement(XmlElement.Img))
    assert(Video.is(embedded("clip.mov")))
    Seq("song.flac", "song.opus", "song.aac").foreach: ref =>
      assert(embedded(ref).isElement(XmlElement.Audio), ref)
  }

  test("an overflowing wiki size is reported and stays a title") {
    final class Reporter extends PageErrorReporter:
      var errors: Seq[(PageErrorKind, String)] = Seq.empty
      override def error(
        kind: PageErrorKind,
        message: String,
        cause: Option[Throwable] = None
      ): Unit =
        errors = errors :+ (kind -> message)
    val reporter: Reporter = Reporter()
    val target: WikiLink.Target = WikiLink.parseTarget("![[pixel.svg|999999999999]]").get
    assert(target.pixels.isEmpty)
    assert(target.title.contains("999999999999"))
    val img: Xml.Element = WikiLink.embed(WikiLink.make(target), target.ref, reporter).get
    assert(img.get("width").isEmpty)
    assert(reporter.errors.map(_._2) == Seq("invalid wiki size '999999999999'"), reporter.errors)
  }

  test("embed image |0 and |320x0 stay titles") {
    val zero: WikiLink.Target = WikiLink.parseTarget("![[pixel.svg|0]]").get
    assert(zero.title.contains("0"))
    assert(zero.pixels.isEmpty)
    val zeroImg: Xml.Element = WikiLink.embed(WikiLink.make(zero), zero.ref).get
    assert(zeroImg.get("width").isEmpty)
    assert(zeroImg.get("height").isEmpty)
    val flat: WikiLink.Target = WikiLink.parseTarget("![[pixel.svg|320x0]]").get
    assert(flat.title.contains("320x0"))
    assert(flat.pixels.isEmpty)
    val flatImg: Xml.Element = WikiLink.embed(WikiLink.make(flat), flat.ref).get
    assert(flatImg.get("width").isEmpty)
    assert(flatImg.get("height").isEmpty)
  }

  test("a non-transclude numeric pipe does not set data-wiki-width") {
    val made: Xml.Element = WikiLink.make(WikiLink.parseTarget("[[notes|320]]").get)
    assert(made.get("data-wiki-label").contains("320"))
    assert(made.getText == "[[320]]")
    assert(made.get("data-wiki-width").isEmpty)
    assert(made.get("data-wiki-height").isEmpty)
  }

  test("a digits-only wiki label is not an image width") {
    val anchor: Xml.Element = Xml
      .element(XmlElement.A)
      .addClass("wiki-link")
      .addClass("transclude")
      .setHref("pixel.svg")
      .set("data-wiki-label", "640")
      .setText("![[640]]")
    val img: Xml.Element = WikiLink.embed(anchor, "pixel.svg").get
    val dumped: String = render(img)
    assert(img.isElement(XmlElement.Img), dumped)
    assert(img.get("width").isEmpty, dumped)
    assert(img.get("height").isEmpty, dumped)
  }

  test("data-wiki-width wins over a numeric label") {
    val anchor: Xml.Element = Xml
      .element(XmlElement.A)
      .addClass("wiki-link")
      .addClass("transclude")
      .setHref("pixel.svg")
      .set("data-wiki-width", "320")
      .set("data-wiki-height", "240")
      .set("data-wiki-label", "640")
      .setText("![[640]]")
    val img: Xml.Element = WikiLink.embed(anchor, "pixel.svg").get
    val dumped: String = render(img)
    assert(img.get("width").contains("320"), dumped)
    assert(img.get("height").contains("240"), dumped)
  }

  test("a caption-only transclude still embeds") {
    val anchor: Xml.Element = Xml
      .element(XmlElement.A)
      .addClass("wiki-link")
      .addClass("transclude")
      .setHref("pixel.svg")
      .set("data-wiki-label", "A caption")
      .setText("![[A caption]]")
    val img: Xml.Element = WikiLink.embed(anchor, "pixel.svg").get
    assert(img.isElement(XmlElement.Img), render(img))
  }

  test("a path-only video transclusion captions the file name") {
    val target: WikiLink.Target = WikiLink.parseTarget("![[dir/real.mp4]]").get
    val embedded: Xml.Element = WikiLink.embed(WikiLink.make(target), target.ref).get
    val dumped: String = render(embedded).replaceAll("\\s+", " ")
    assert(dumped.contains("Open video: real.mp4"), dumped)
    assert(!dumped.contains("Open video: dir/real.mp4"), dumped)
  }

  // href is the label on purpose. Resolution must read data-wiki-ref, not the label and not the text node.
  test("resolve uses data-wiki-ref when the label differs and the text node is gone") {
    withSite: site =>
      val home: Page = site.pages.pages.find(_.title == "Home").get
      val made: Xml.Element = WikiLink.make(WikiLink.parseTarget("[[notes|Visible Label]]").get)
      assert(made.get("data-wiki-ref").contains("notes"))
      assert(made.get("data-wiki-label").contains("Visible Label"))
      val labeled: Xml.Element = made.setHref("Visible Label")
      val stripped: Xml.Element = labeled.setChildren(Seq.empty)
      val resolved: Xml.Element = home.content.get.resolveConverted(
        Xml.element(XmlElement.P).setChildren(Seq(labeled, stripped))
      )
      val links: Seq[Xml.Element] = resolved.elements(_.isA)
      assert(links.size == 2)
      val kept: Xml.Element = links.head
      val gone: Xml.Element = links(1)
      assert(kept.getHref.contains("/notes.html"), kept.getHref.toString)
      assert(!kept.getHref.exists(_.contains("decoy")))
      assert(kept.getText == "[[Visible Label]]", kept.getText)
      assert(!kept.getText.contains("Notes Title"))
      assert(!kept.has(Link.UnresolvedLinkClass))
      assert(gone.getHref.contains("/notes.html"), gone.getHref.toString)
      assert(!gone.getHref.exists(_.contains("decoy")))
      assert(gone.getText.isEmpty)
      assert(!gone.has(Link.UnresolvedLinkClass))
  }

  private def withSite(body: Site => Unit): Unit =
    TempSite.withSite(Map(
      "_site_config.yml" ->
        """title: Wiki Link Fixture
          |description: WikiLink resolve tests
          |domain: wiki-link.test
          |author: Test
          |email: test@wiki-link.test
          |""".stripMargin,
      "index.md" ->
        """---
          |title: Home
          |---
          |Home.
          |""".stripMargin,
      "notes.md" ->
        """---
          |title: Notes Title
          |---
          |Notes.
          |""".stripMargin,
      "decoy.md" ->
        """---
          |title: Visible Label
          |---
          |Decoy.
          |""".stripMargin
    )): (site, _) =>
      body(site)
