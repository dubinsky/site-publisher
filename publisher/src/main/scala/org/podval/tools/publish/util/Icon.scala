package org.podval.tools.publish.util

import org.podval.xml.Xml
import org.podval.xml.dsl.{*, given}
import zio.blocks.schema.yaml.{Yaml, YamlCodec}

final class Icon(val name: String, val style: Icon.Style):
  // Nullary, so `.html` stays an element. A default parameter eta-expands to `Boolean => Element`.
  def html: Xml.Element = html(ariaHidden = false)

  /** Set when the accessible name is on the parent. The footer icon is not hidden. */
  def html(ariaHidden: Boolean): Xml.Element =
    span(
      className += "icon-span",
      className += style.classNames,
      className += s"fa-$name"
    ).set("aria-hidden", Option.when(ariaHidden)("true"))

object Icon:
  val file = Icon("file", Regular)
  val key = Icon("key", Solid)
  val folder = Icon("folder", Regular)
  val note = Icon("note-sticky", Regular)
  val envelope = Icon("envelope", Regular)
  val calendar = Icon("calendar", Regular)
  val tag = Icon("tag", Solid)
  val tags = Icon("tags", Solid)
  val list = Icon("list", Solid)
  val errors = Icon("circle-xmark", Regular)
  val pdf = Icon("file-pdf", Regular)
  val fileLines = Icon("file-lines", Regular)
  // Solid: Regular `images` is Font Awesome Pro and renders as an empty icon.
  val images = Icon("images", Solid)
  val tableList = Icon("table-list", Solid)
  val book = Icon("book", Solid)
  val gear = Icon("gear", Solid)
  val arrowUp = Icon("arrow-up", Solid)
  val arrowLeft = Icon("arrow-left", Solid)
  val arrowRight = Icon("arrow-right", Solid)
  val arrowRightLong = Icon("arrow-right-long", Solid)
  val rss = Icon("rss", Solid)
  def brand(name: String) = Icon(name, Brands)

  sealed abstract class Style:
    final def classNames: String = s"grey $additions fa-$name"
    def name: String
    def additions: String

  case object Solid extends Style:
    override def name: String = "solid"
    override def additions: String = "fa-classic"

  case object Regular extends Style:
    override def name: String = "regular"
    override def additions: String = "fa-classic"

  case object Brands extends Style:
    override def name: String = "brands"
    override def additions: String = "fa-lg"

  object Style:
    private val all: Set[Style] = Set(Solid, Regular, Brands)

    def codec: YamlCodec[Style] = new YamlCodec[Style]:
      def encodeValue(style: Style): Yaml = Yaml.Scalar(style.name)

      def decodeValue(yaml: Yaml): Style = yaml match
        case Yaml.Scalar(value, _) => all.find(_.name == value.trim) match
          case Some(style) => style
          case None => error(s"Unknown style: $value")
        case _ => error("Expected scalar value")
