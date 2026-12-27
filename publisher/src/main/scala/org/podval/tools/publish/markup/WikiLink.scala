package org.podval.tools.publish.markup

import org.podval.tools.publish.util.{Files, Media, Strings}
import org.podval.xml.{CssClass, Xml, XmlAttribute, XmlElement}
import java.util.Locale

object WikiLink:
  final case class PixelSize(width: Int, height: Option[Int], raw: String)

  final case class Ref(href: String, fragment: Option[String]):
    def written: String = fragment.fold(href)(value => s"$href#$value")

  final case class Target(
    transclude: Boolean,
    target: Ref,
    pixels: Option[PixelSize],
    title: Option[String]
  ):
    def path: String = target.href
    def fragment: Option[String] = target.fragment
    def ref: String = target.written

    def displayLabel: String = title.orElse(pixels.map(_.raw)).getOrElse(ref)

  // Obsidian `![[image|WIDTH]]` / `![[image|WIDTHxHEIGHT]]` (pixels).
  private val imageSizeBoth = raw"(\d+)[xX](\d+)".r
  private val imageSizeWidth = raw"(\d+)".r

  // Obsidian pixels: positive digits, optional `x`/`X` height. `|0` and `|320x0` are not sizes.
  private[markup] def pixelSize(text: String): Option[PixelSize] =
    text match
      case imageSizeBoth(width, height) =>
        (width.toIntOption.filter(_ > 0), height.toIntOption.filter(_ > 0)) match
          case (Some(w), Some(h)) => Some(PixelSize(w, Some(h), text))
          case _ => None
      case imageSizeWidth(width) =>
        width.toIntOption.filter(_ > 0).map(w => PixelSize(w, None, text))
      case _ =>
        None

  private def looksLikeSize(text: String): Boolean =
    imageSizeBoth.matches(text) || imageSizeWidth.matches(text)

  private def isZeroSize(text: String): Boolean =
    text match
      case imageSizeBoth(width, height) =>
        width.toIntOption.contains(0) || height.toIntOption.contains(0)
      case imageSizeWidth(width) =>
        width.toIntOption.contains(0)
      case _ =>
        false

  def fromStored(transclude: Boolean, ref: String, label: Option[String]): Target =
    val (path: String, fragmentRaw: Option[String]) = Strings.splitFirst(ref, '#')
    val fragment: Option[String] = fragmentRaw.filter(_.nonEmpty)
    val token: Option[String] = label.map(_.trim).filter(text => text.nonEmpty && text != ref)
    val pixels: Option[PixelSize] = token.flatMap(pixelSize)
    val title: Option[String] = if pixels.nonEmpty then None else token
    Target(transclude, Ref(path, fragment), pixels, title)

  private def fromAnchor(element: Xml.Element, ref: String): Target =
    val (path: String, fragmentRaw: Option[String]) = Strings.splitFirst(ref, '#')
    val fragment: Option[String] = fragmentRaw.filter(_.nonEmpty)
    val caption: Option[String] =
      element.getNonEmpty("data-wiki-label").filter(_ != ref)
    val width: Option[Int] = element.get("data-wiki-width").flatMap(positiveInt)
    val height: Option[Int] = element.get("data-wiki-height").flatMap(positiveInt)
    val pixels: Option[PixelSize] = width.map(w => PixelSize(w, height, caption.getOrElse(w.toString)))
    Target(isTranscluded(element), Ref(path, fragment), pixels, caption)

  private def positiveInt(raw: String): Option[Int] =
    raw.toIntOption.filter(_ > 0)

  def parseTarget(raw: String): Option[Target] =
    val trimmed: String = raw.trim
    val transclude: Boolean = trimmed.startsWith(startTransclusion)
    val open: String =
      if transclude then startTransclusion
      else if trimmed.startsWith(startLink) then startLink
      else ""
    if open.isEmpty || !trimmed.endsWith(end) then None
    else
      val inner: String = trimmed.substring(open.length, trimmed.length - end.length).trim
      val (refRaw: String, labelRaw: Option[String]) = Strings.split(inner, '|')
      val ref: String = refRaw.trim
      val label: Option[String] = labelRaw.map(_.trim).filter(_.nonEmpty)
      Option.when(ref.nonEmpty)(fromStored(transclude, ref, label))

  private object WikiLinkClass extends CssClass("wiki-link")

  private object TranscludeClass extends CssClass("transclude")

  private[markup] val startTransclusion: String = "![["
  private[markup] val startLink: String = "[["
  private[markup] val end: String = "]]"

  def isTranscluded(element: Xml.Element): Boolean = element.has(TranscludeClass)

  def make(target: Target): Xml.Element =
    Xml
      .element(XmlElement.A)
      .add(WikiLinkClass)
      .add(Option.when(target.transclude)(TranscludeClass))
      .set(XmlAttribute.Href, Option.when(target.ref.nonEmpty)(target.ref))
      .set("data-wiki-ref", target.ref)
      .set("data-wiki-label", target.displayLabel)
      .set("data-wiki-width", Option.when(target.transclude)(target.pixels.map(_.width.toString)).flatten)
      .set(
        "data-wiki-height",
        Option.when(target.transclude)(target.pixels.flatMap(_.height).map(_.toString)).flatten
      )
      .setText(wikiLinkText(target.transclude, target.displayLabel))

  private[markup] def wikiLinkStart(transclude: Boolean): String =
    if transclude then startTransclusion else startLink

  private[markup] def wikiLinkText(transclude: Boolean, text: String): String =
    s"${wikiLinkStart(transclude)}$text$end"

  def linkText(element: Xml.Element, text: String): String =
    if element.has(WikiLinkClass)
    then wikiLinkText(isTranscluded(element), text)
    else text

  // see https://obsidian.md/help/embeds
  def embed(
    element: Xml.Element,
    ref: String,
    errorReporter: PageErrorReporter = PageErrorReporter.Silent
  ): Option[Xml.Element] =
    val target: Target = fromAnchor(element, ref)
    reportInvalidSize(target, errorReporter)
    val embedded: Option[Xml.Element] = Files.nameAndExtension(target.path)._2.map(_.toLowerCase(Locale.ROOT)) match
      case Some(extension) if Media.isImage(extension) =>
        // Note: FlexMark inlines image links for the ![]() references, so I do not get to do it -
        // and it does not process image sizes...
        val alt: String =
          target.title.filterNot(looksLikeSize).getOrElse(Files.lastSegment(target.path))
        Some(Xml
          .element(XmlElement.Img)
          .set(XmlAttribute.Src, target.path)
          .set(XmlAttribute.Alt, alt)
          .set("width", target.pixels.map(_.width.toString))
          .set("height", target.pixels.flatMap(_.height).map(_.toString))
        )
      case Some(extension) if Media.isAudio(extension) =>
        Some(Xml
          .element(XmlElement.Audio)
          .set(XmlAttribute.Src, target.path)
          .set("controls", "controls")
        )
      case Some(extension) if Media.isVideo(extension) =>
        val label: String = target.title.getOrElse(embedLabel(element, target.path))
        Some(Video.make(target.path, label))
      case Some("pdf") =>
        Some(PdfEmbed.fromRef(target, element, errorReporter))
      case _ =>
        None
    embedded.map(AssetRef.markWikiEmbed)

  private def reportInvalidSize(target: Target, errorReporter: PageErrorReporter): Unit =
    target.title.filter(looksLikeSize).filterNot(isZeroSize).filter(_ => target.pixels.isEmpty).foreach: raw =>
      errorReporter.error(PageErrorKind.InvalidAttribute, s"invalid wiki size '$raw'")

  private[markup] def embedLabel(element: Xml.Element, path: String): String =
    val name: String = wikiEmbedInner(element)
    val fileName: String = Files.lastSegment(path)
    val ext: Option[String] = Files.nameAndExtension(name)._2.map(_.toLowerCase(Locale.ROOT))
    if name.isEmpty || name == path || ext.exists(Media.isAsset) then fileName
    else name

  private def wikiEmbedInner(element: Xml.Element): String =
    val inner: String = element.getText.trim.stripPrefix(startTransclusion).stripSuffix(end).trim
    Strings.splitFirst(inner, '#')._1.trim
