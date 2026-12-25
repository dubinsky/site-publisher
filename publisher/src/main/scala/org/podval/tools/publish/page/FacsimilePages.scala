package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.markup.{Figure, Messages, Pb}
import org.podval.tools.publish.path.{Path, UrlPath}
import org.podval.tools.publish.site.HttpUrl
import org.podval.xml.{CssClass, Xml, XmlAttribute, XmlElement}

/** Per-document facsimile viewer: JPEG URLs and scroller XML. `pb` hrefs are filled at render. */
object FacsimilePages:
  object ScrollerClass extends CssClass("facsimile-scroller")

  val fileName: String = "facsimile"
  val textTarget: String = "text"
  val facsimileTarget: String = "facsimile"

  /** The aside is a pane from this width. `facsimile-aside.css` repeats it as a literal: `var()` is not valid in `@media`. */
  val asideMedia: String = "screen and (min-width: 1312px)"

  def needed(page: FullMarkupPage): Boolean =
    page.site.config.facsimilesUrl.isDefined &&
    !page.isTranslation &&
    !page.isReading &&
    present(page).nonEmpty

  def path(document: Page): Path = document.path.add(fileName).html

  /** Collector inbound remainder `facsimile, P` → `P, facsimile` (`/rgada/facsimile/029`). */
  def inboundRemainder(remainder: Seq[String]): Option[Seq[String]] =
    remainder match
      case Seq(`fileName`, document) if document.nonEmpty => Some(Seq(document, fileName))
      case _ => None

  def imageUrl(
    base: String,
    sourceDirectory: Seq[String],
    n: String,
    facs: Option[String]
  ): String =
    facs.map(_.trim).filter(_.nonEmpty).map(UrlPath.encodeAbsolute).getOrElse:
      val slash: String = if base.endsWith("/") then base else s"$base/"
      val dir: String = sourceDirectory.map(UrlPath.encodePath).mkString("/")
      val mid: String = if dir.isEmpty then "" else s"$dir/"
      s"$slash$mid${UrlPath.encodePath(n)}.jpg"

  def original(page: Page): Page =
    // A reading maps to its base sibling first. A translation of that sibling then maps as before.
    val stripped: Page = page.originalOfReading.getOrElse(page)
    if !stripped.isTranslation then stripped
    else
      val base: String = stripped.baseName
      stripped.parent.toSeq.flatMap: directory =>
        directory.site.pages.originalSibling(directory, base)
      .headOption.getOrElse(stripped)

  def imageFor(
    document: FullMarkupPage,
    n: String,
    pb: Pb,
    facsimilesUrl: HttpUrl
  )(using Language.Spec): (String, String) =
    val base: String = facsimilesUrl.written
    val sourceDir: Seq[String] = document.sourcePath.map(_.path.init).getOrElse(Seq.empty)
    val url: String = imageUrl(base, sourceDir, n, pb.facs)
    val alt: String = Messages.text("format.facsimileAlt", "n" -> displayName(document, n))
    (url, alt)

  def resolveLink(element: Xml.Element, page: Page, isChunked: Boolean): Xml.Element =
    given Language.Spec = page.site.languageSpec
    if !Pb.is(element) then element
    else page.site.pages.facsimilePage(page) match
      case None => element
      case Some(viewer) =>
        element.getId.filter(_.nonEmpty).fold(element): id =>
          val linked: Xml.Element = element.setHref(viewer.publicHref(Some(id)))
          val targeted: Xml.Element = NamedWindows.targetAttr(viewer).fold(
            linked.set(XmlAttribute.Target, facsimileTarget)
          )(name => linked.set(XmlAttribute.Target, name))
          // Chunk anchors keep today's href. The companion is the unchunked page only.
          if isChunked then targeted
          else page match
            case full: FullMarkupPage if needed(full) =>
              val found: Option[(String, Pb)] = present(full).find((n, _) => Pb.pageId(n) == id)
              found.fold(targeted): (n, pb) =>
                full.site.config.facsimilesUrl.fold(targeted): facsimilesUrl =>
                  val (url, alt) = imageFor(full, n, pb, facsimilesUrl)
                  targeted.set("data-facsimile-src", url).set("data-facsimile-alt", alt)
            case _ => targeted

  /** Primary `img` has no `src`: `display: none` would not cancel that fetch. */
  def aside(document: FullMarkupPage): Option[Xml.Element] =
    document.site.config.facsimilesUrl.zip(present(document).headOption).map: (facsimilesUrl, first) =>
      asideFor(document, first._1, first._2, facsimilesUrl)

  private def asideFor(document: FullMarkupPage, n: String, pb: Pb, facsimilesUrl: HttpUrl): Xml.Element =
    given Language.Spec = document.site.languageSpec
    val (url, alt) = imageFor(document, n, pb, facsimilesUrl)
    val img: Xml.Element = Xml.element(XmlElement.Img)
      .addClass("facsimile-aside-img")
      .set(XmlAttribute.Alt, alt)
      .set("decoding", "async")
      .set("data-facsimile-src", url)
      .set("data-facsimile-current", Pb.pageId(n))
    val status: Xml.Element = Xml.element(XmlElement.P)
      .addClass("facsimile-aside-status")
      .set(XmlAttribute.Hidden, "hidden")
      .set("data-missing", Messages.text("pb.missing"))
      .set("data-error", Messages.text("pb.scanFailed"))
    val fallback: Xml.Element = Xml.element(XmlElement.Img)
      .set(XmlAttribute.Alt, alt)
      .set("decoding", "async")
    val source: Xml.Element = Xml.element(XmlElement.Source)
      .set("media", asideMedia)
      .set("srcset", url)
    val picture: Xml.Element = Xml.element(XmlElement.Picture).setChildren(Seq(source, fallback: Xml.Node))
    val noscript: Xml.Element = Xml.element(XmlElement.Noscript).setChildren(Seq(picture: Xml.Node))
    val frame: Xml.Element = Xml.element(XmlElement.Div)
      .addClass("facsimile-aside-frame")
      .setChildren(Seq(img, status, noscript: Xml.Node))
    document.withInterfaceLang(
      Xml.element(XmlElement.Aside)
        .addClass("facsimile-aside")
        .set("aria-label", document.site.terms.heading("facsimile"))
        .setChildren(Seq(frame))
    )

  def scroller(viewer: FacsimilePage): Xml.Element =
    given Language.Spec = viewer.site.languageSpec
    val document: FullMarkupPage = viewer.document
    val figures: Xml.Nodes = present(document).map((n, pb) => pageFigure(document, n, pb))
    Xml.element(XmlElement.Div).add(ScrollerClass).setChildren(figures)

  private def present(document: FullMarkupPage): Seq[(String, Pb)] =
    document.doc.flatMap(_.documentHeader).toSeq.flatMap(_.pbs).flatMap: pb =>
      pb.n.filter(_ => !pb.isMissing).map(n => (n, pb))

  private def displayName(document: FullMarkupPage, n: String): String =
    StoreTree.collectionPageType(document).displayName(n)

  private def pageFigure(document: FullMarkupPage, n: String, pb: Pb)(using Language.Spec): Xml.Element =
    val id: String = Pb.pageId(n)
    val facsimilesUrl: HttpUrl = document.site.config.facsimilesUrl match
      case Some(url) => url
      case None => return Xml.element(XmlElement.Figure)
    val (url, alt) = imageFor(document, n, pb, facsimilesUrl)
    val display: String = displayName(document, n)
    val img: Xml.Element = Xml.element(XmlElement.Img)
      .setId(id)
      .set(XmlAttribute.Alt, alt)
      .set(XmlAttribute.Src, url)
      .set("loading", "lazy")
    val link: Xml.Element =
      val a: Xml.Element = Xml.element(XmlElement.A)
        .setHref(document.publicHref(Some(id)))
        .setChildren(Seq(img: Xml.Node))
      NamedWindows.targetAttr(document).fold(a.set(XmlAttribute.Target, textTarget))(name =>
        a.set(XmlAttribute.Target, name)
      )
    Figure.make(Seq(Xml.text(display)), Seq(link: Xml.Node))
