package org.podval.tools.publish.markup

import org.podval.xml.{Xml, XmlCodec}
import XmlCodec.given
import zio.blocks.schema.{Modifier, Schema}

/** TEI `entityLists` catalog specs: kind + role buckets (site-wide members).
  * Harvested from the raw tree; member lists are generated in `page.EntityLists`.
  * List subpages are direct store children of the catalog; each list page is `By` of `name`,
  * resolved on `site.terms`. */
object EntityListSpec:
  final case class Index(
    ref: Option[String] = None,
    plural: Boolean = false,
    @Modifier.config(XmlCodec.Element, "title")
    @Modifier.alias("tei-title")
    title: Option[String] = None,
    // One `<ptr target>`. A second is leftover. A child `<ref>` collides with `@ref` and fails too.
    @Modifier.config(XmlCodec.Element, "ptr")
    describedBy: Option[Xml.Element] = None,
    lists: Seq[EntityList] = Seq.empty
  ) derives CanEqual

  object Index:
    given schema: Schema[Index] = Schema.derived
    val codec: XmlCodec[Index] = XmlCodec.derived(EntityList.codec)

  final case class Decoded(
    label: IndexLabel,
    title: Option[String],
    describedBy: Option[Xml.Element],
    lists: Seq[EntityList]
  ) derives CanEqual

  def decoded(raw: Index, label: IndexLabel): Decoded =
    Decoded(label, raw.title, raw.describedBy, raw.lists)

  def fromRoot(xml: Xml.Element): Index =
    Index.codec.decode(xml).fold(err => throw err, identity)

  def harvest(xml: Xml.Element): Option[Index] =
    XmlRoot.of(xml.getName.localName) match
      case Some(XmlRoot.EntityList) => Some(fromRoot(xml))
      case Some(XmlRoot.Store) => None
      case Some(XmlRoot.Tei) => None
      case Some(XmlRoot.Entity(_)) => None
      case Some(XmlRoot.DocBook) => None
      case None => None
