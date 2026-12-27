package org.podval.tools.publish.markup

import org.podval.metadata.Language
import org.podval.tools.publish.util.Files
import org.podval.xml.{CssClass, Xml, XmlAttribute, XmlElement}
import java.net.{URI, URLDecoder}
import java.nio.charset.StandardCharsets
import java.util.Locale

/** Markup-neutral video IR. CSS styles only these classes.
  * Local file: `<video class="video" controls>`. YouTube/Vimeo: `<iframe class="video-embed">`. */
object Video:
  object Class extends CssClass("video")
  object EmbedClass extends CssClass("video-embed")
  object LinkClass extends CssClass("video-link")

  def is(element: Xml.Element): Boolean =
    element.isElement(XmlElement.Video) && element.has(Class)

  def isEmbed(element: Xml.Element): Boolean =
    element.isElement(XmlElement.Iframe) && element.has(EmbedClass)

  def make(src: String, label: String): Xml.Element =
    val href: String = src
    val text: String = Option(label).map(_.trim).filter(_.nonEmpty).getOrElse(src)
    Xml
      .element("video")
      .add(Class)
      .set(XmlAttribute.Src, href)
      .set("controls", "controls")
      .set("aria-label", text)
      .setChildren(Seq(openLink(href, text)))

  def embedSrc(url: String): Option[String] =
    val trimmed: String = url.trim
    if trimmed.isEmpty then None
    else
      try
        val lower: String = trimmed.toLowerCase(Locale.ROOT)
        val absolute: String =
          if lower.startsWith("https://") || lower.startsWith("http://") then trimmed
          else if trimmed.startsWith("//") then s"https:$trimmed"
          else s"https://$trimmed"
        val uri: URI = URI(absolute)
        val host: String = Option(uri.getHost).map(_.toLowerCase(Locale.ROOT)).getOrElse("")
        val path: Seq[String] =
          Option(uri.getRawPath).getOrElse("").split('/').toSeq.filter(_.nonEmpty).map(decode)
        if isHost(host, "player.vimeo.com") then
          path match
            case kind +: id +: _ if kind.equalsIgnoreCase("video") && vimeoId(id) => Some(trimmed)
            case _ => None
        else if isHost(host, "vimeo.com") then
          path match
            case id +: Nil if vimeoId(id) => Some(s"https://player.vimeo.com/video/$id")
            case _ => None
        else if isHost(host, "youtube-nocookie.com") then
          path match
            case kind +: id +: _ if kind.equalsIgnoreCase("embed") && youtubeId(id) => Some(trimmed)
            case _ => None
        else if isHost(host, "youtu.be") then
          path match
            case id +: Nil if youtubeId(id) => Some(s"https://www.youtube.com/embed/$id")
            case _ => None
        else if isHost(host, "youtube.com") then
          path match
            case kind +: id +: _ if kind.equalsIgnoreCase("embed") && youtubeId(id) => Some(trimmed)
            case kind +: _ if kind.equalsIgnoreCase("watch") =>
              val pairs: Seq[String] = Option(uri.getRawQuery).fold(Seq.empty)(_.split('&').toSeq)
              pairs.flatMap: pair =>
                val (key, rest) = pair.span(_ != '=')
                if decode(key) == "v" && rest.startsWith("=") then
                  val value: String = decode(rest.drop(1))
                  Option.when(youtubeId(value))(value)
                else None
              .headOption
              .map(id => s"https://www.youtube.com/embed/$id")
            case _ => None
        else None
      catch
        case _: java.net.URISyntaxException => None
        case _: IllegalArgumentException => None

  def provider(url: String): Option[String] =
    val trimmed: String = url.trim
    if trimmed.isEmpty then None
    else
      try
        val lower: String = trimmed.toLowerCase(Locale.ROOT)
        val absolute: String =
          if lower.startsWith("https://") || lower.startsWith("http://") then trimmed
          else if trimmed.startsWith("//") then s"https:$trimmed"
          else s"https://$trimmed"
        val host: String = Option(URI(absolute).getHost).map(_.toLowerCase(Locale.ROOT)).getOrElse("")
        if isHost(host, "youtube.com") || isHost(host, "youtu.be") || isHost(host, "youtube-nocookie.com") then
          Some("YouTube")
        else if isHost(host, "vimeo.com") || isHost(host, "player.vimeo.com") then
          Some("Vimeo")
        else None
      catch
        case _: java.net.URISyntaxException => None
        case _: IllegalArgumentException => None

  def defaultTitle(src: String)(using Language.Spec): String =
    provider(src) match
      case Some(name) => Messages.text("video.embeddedProvider", "provider" -> name)
      case None => Messages.text("video.embedded")

  def normalize(
    element: Xml.Element,
    errorReporter: PageErrorReporter = PageErrorReporter.Silent
  ): Xml.Element =
    if element.isElement(XmlElement.Video) then normalizeLocal(element)
    else if element.isElement(XmlElement.Iframe) then
      element.get(XmlAttribute.Src).flatMap(embedSrc) match
        case Some(src) =>
          val withSrc: Xml.Element =
            if element.get(XmlAttribute.Src).contains(src) then element
            else element.set(XmlAttribute.Src, src)
          val withClass: Xml.Element =
            if isEmbed(withSrc) then withSrc else withSrc.add(EmbedClass)
          if withClass.getNonEmpty(XmlAttribute.Title).isDefined then withClass
          else
            given Language.Spec = errorReporter.languageSpec
            withClass.set(XmlAttribute.Title, defaultTitle(src))
        case None => element
    else element

  private def normalizeLocal(element: Xml.Element): Xml.Element =
    val withClass: Xml.Element = if is(element) then element else element.add(Class)
    val withControls: Xml.Element =
      if withClass.get("controls").isDefined then withClass
      else withClass.set("controls", "controls")
    val src: Option[String] = withControls.get(XmlAttribute.Src).filter(_.nonEmpty)
    val hasMarkup: Boolean = withControls.childElements.nonEmpty
    if hasMarkup || src.isEmpty then withControls
    else
      val label: String = withControls
        .get("aria-label")
        .filter(_.nonEmpty)
        .getOrElse(Files.lastSegment(src.get))
      withControls.setChildren(Seq(openLink(src.get, label)))

  private def isHost(host: String, name: String): Boolean =
    val bare: String = host.stripPrefix("www.")
    bare == name || bare.endsWith("." + name)

  private def decode(raw: String): String =
    URLDecoder.decode(raw, StandardCharsets.UTF_8)

  private def youtubeId(raw: String): Boolean =
    raw.nonEmpty && raw.forall(c => c.isLetterOrDigit || c == '_' || c == '-')

  private def vimeoId(raw: String): Boolean =
    raw.nonEmpty && raw.forall(_.isDigit)

  def watchUrl(url: String): String =
    val trimmed: String = url.trim
    if trimmed.isEmpty then trimmed
    else
      try
        val uri: URI = URI(trimmed)
        val host: String = Option(uri.getHost).map(_.toLowerCase(Locale.ROOT)).getOrElse("")
        val path: Seq[String] =
          Option(uri.getRawPath).getOrElse("").split('/').toSeq.filter(_.nonEmpty).map(decode)
        if isHost(host, "youtube.com") || isHost(host, "youtube-nocookie.com") then
          path match
            case kind +: id +: _ if kind.equalsIgnoreCase("embed") && youtubeId(id) =>
              s"https://www.youtube.com/watch?v=$id"
            case _ => trimmed
        else if isHost(host, "player.vimeo.com") then
          path match
            case kind +: id +: _ if kind.equalsIgnoreCase("video") && vimeoId(id) =>
              s"https://vimeo.com/$id"
            case _ => trimmed
        else trimmed
      catch
        case _: java.net.URISyntaxException => trimmed
        case _: IllegalArgumentException => trimmed

  def printLink(href: String, label: String): Xml.Element =
    Xml.element(XmlElement.P).add(LinkClass).setChildren(Seq(openLink(href, label)))

  def addPrintFallbacks(root: Xml.Element): Xml.Element =
    val children: Seq[Xml.Node] = root.getChildren
    val out: scala.collection.mutable.Buffer[Xml.Node] = scala.collection.mutable.Buffer.empty
    var i: Int = 0
    while i < children.length do
      val node: Xml.Node = children(i)
      node.asElement match
        case Some(child) =>
          val transformed: Xml.Element = addPrintFallbacks(child)
          out += transformed
          val nextIsLink: Boolean =
            children.drop(i + 1).dropWhile(_.isWhitespace).headOption
              .flatMap(_.asElement).exists(_.has(LinkClass))
          if !nextIsLink then
            if is(transformed) then
              transformed.getNonEmpty(XmlAttribute.Src).foreach: src =>
                val label: String = transformed.getNonEmpty("aria-label").getOrElse(Files.lastSegment(src))
                out += printLink(src, label)
            else if isEmbed(transformed) then
              transformed.getNonEmpty(XmlAttribute.Src).foreach: src =>
                val href: String = watchUrl(src)
                val label: String = transformed.getNonEmpty(XmlAttribute.Title).getOrElse(href)
                out += printLink(href, label)
        case None =>
          out += node
      i += 1
    root.setChildren(out.toSeq)

  private def openLink(href: String, label: String): Xml.Element =
    Xml.element(XmlElement.A).set(XmlAttribute.Href, href).setText(s"Open video: $label")
