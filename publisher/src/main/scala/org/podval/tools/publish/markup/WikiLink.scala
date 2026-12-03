package org.podval.tools.publish.markup

import org.podval.tools.publish.util.{Files, Media, Strings}
import org.podval.xml.{CssClass, Xml, XmlAttribute, XmlElement}

object WikiLink:
  final case class Target(transclude: Boolean, ref: String, label: Option[String])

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
      Option.when(ref.nonEmpty)(Target(transclude, ref, label))

  private object WikiLinkClass extends CssClass("wiki-link")

  private object TranscludeClass extends CssClass("transclude")

  private[markup] val startTransclusion: String = "![["
  private[markup] val startLink: String = "[["
  private[markup] val end: String = "]]"

  def isTranscluded(element: Xml.Element): Boolean = element.has(TranscludeClass)

  def make(transclude: Boolean, ref: String, title: Option[String]): Xml.Element =
    val label: String = title.getOrElse(ref)
    Xml
      .element(XmlElement.A)
      .add(WikiLinkClass)
      .add(Option.when(transclude)(TranscludeClass))
      .set(XmlAttribute.Href, Option.when(ref.nonEmpty)(ref))
      .set("data-wiki-ref", ref)
      .set("data-wiki-label", label)
      .setText(wikiLinkText(transclude, label))

  private[markup] def wikiLinkStart(transclude: Boolean): String =
    if transclude then startTransclusion else startLink

  private[markup] def wikiLinkText(transclude: Boolean, text: String): String =
    s"${wikiLinkStart(transclude)}$text$end"

  def linkText(element: Xml.Element, text: String): String =
    if element.has(WikiLinkClass)
    then wikiLinkText(isTranscluded(element), text)
    else text

  // see https://obsidian.md/help/embeds
  def embed(element: Xml.Element, ref: String): Option[Xml.Element] =
    val (path: String, _) = Strings.splitFirst(ref, '#')
    val embedded: Option[Xml.Element] = Files.nameAndExtension(path)._2.map(_.toLowerCase) match
      case Some(extension) if Media.isImage(extension) =>
        // Note: FlexMark inlines image links for the ![]() references, so I do not get to do it -
        // and it does not process image sizes...
        val (width: Option[Int], height: Option[Int]) = imageSize(element.get("data-wiki-label").getOrElse(""))
        Some(Xml
          .element(XmlElement.Img)
          .set(XmlAttribute.Src, path)
          .set(XmlAttribute.Alt, s"Image: $path")
          .set("width", width.map(_.toString))
          .set("height", height.map(_.toString))
        )
      case Some(extension) if Media.isAudio(extension) =>
        Some(Xml
          .element(XmlElement.Audio)
          .set(XmlAttribute.Src, path)
          .set("controls", true.toString)
        )
      case Some(extension) if Media.isVideo(extension) =>
        Some(Video.make(path, embedLabel(element, path)))
      case Some("pdf") =>
        Some(PdfEmbed.fromRef(ref, embedLabel(element, path)))
      case _ =>
        None
    embedded.map(AssetRef.markWikiEmbed)

  private def embedLabel(element: Xml.Element, path: String): String =
    val name: String = wikiEmbedInner(element)
    val fileName: String = path.split('/').lastOption.getOrElse(path)
    val ext: Option[String] = Files.nameAndExtension(name)._2.map(_.toLowerCase)
    if name.isEmpty || name == path || ext.exists(Media.isAsset) then fileName
    else name

  // Obsidian `![[image|WIDTH]]` / `![[image|WIDTHxHEIGHT]]` (pixels). Size is `data-wiki-label`.
  private val imageSizeBoth = raw"(\d+)[xX](\d+)".r
  private val imageSizeWidth = raw"(\d+)".r

  private def wikiEmbedInner(element: Xml.Element): String =
    val inner: String = element.getText.trim.stripPrefix(startTransclusion).stripSuffix(end).trim
    Strings.splitFirst(inner, '#')._1.trim

  private def imageSize(text: String): (Option[Int], Option[Int]) =
    text.trim match
      case imageSizeBoth(width, height) =>
        (positivePx(width), positivePx(height)) match
          case (Some(w), Some(h)) => (Some(w), Some(h))
          case _ => (None, None)
      case imageSizeWidth(width) => (positivePx(width), None)
      case _ => (None, None)

  private def positivePx(raw: String): Option[Int] =
    raw.toIntOption.filter(_ > 0)
