package org.podval.tools.publish.markup

import org.podval.xml.Xml

final class Ids private(anchors: Seq[Ids.Id]):
  private def getById(id: String): Option[Ids.Id] = anchors.find(_.id == id)
  def sectionOf(id: String): Option[String] = getById(id).flatMap(_.sectionId)
  def resolve(id: String): Option[Link.ToFragment] =
    getById(id).map: anchor =>
      if anchor.sectionId.contains(id) then
        Link.ToSection.single(Section(id, s"#$id", Seq.empty))
      else
        Link.ToId(anchor.id)

object Ids:
  val empty: Ids = new Ids(Seq.empty)

  private final class Id(
    val id: String,
    val sectionId: Option[String]
  )
  
  def apply(
    xml: Xml.Element
  ): Ids = new Ids(
    xml.gatherWithContext(
      gatherElement = (element, parent) =>
        element.getId.filter(_.nonEmpty).map: id =>
          val sectionId: Option[String] =
            if Section.is(element) then Some(id)
            else parent.flatMap(_.getId)
          Id(id, sectionId),
      isContext = Section.is
    )
  )
