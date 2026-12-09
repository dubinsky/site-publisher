package org.podval.tools.publish.prose

import org.podval.tools.publish.markup.{Markup, XmlMarkup}

enum SourceKind[+M] derives CanEqual:
  case Prose(formatter: ProseFormatter)
  case Xml(markup: M)
  case XmlUnclassified
  case Other

object SourceKind:
  def classify[M](
    extension: Option[String],
    rootLocalName: Option[String] = None,
    markupForElement: String => Option[M] = (_: String) => None,
    xmlExtension: String = XmlMarkup.extension
  ): SourceKind[M] =
    if extension.contains(xmlExtension) then
      rootLocalName.flatMap(markupForElement).fold(SourceKind.XmlUnclassified)(SourceKind.Xml(_))
    else extension.flatMap(Markup.forExtension) match
      case Some(markup) =>
        markup.formatter match
          case Some(formatter) => SourceKind.Prose(formatter)
          case None =>
            rootLocalName.flatMap(markupForElement).fold(SourceKind.Other)(SourceKind.Xml(_))
      case None =>
        rootLocalName.flatMap(markupForElement).fold(SourceKind.Other)(SourceKind.Xml(_))
