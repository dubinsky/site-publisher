package org.podval.tools.publish.prose

import org.podval.tools.publish.markup.{Markup, XmlMarkup}

enum SourceKind derives CanEqual:
  case Prose(formatter: ProseFormatter)
  case Xml(markup: Markup) // Markup.forElement on the root local name; unknown root is not this
  case Other

object SourceKind:
  def classify(extension: Option[String], rootLocalName: Option[String] = None): SourceKind =
    val formatter: Option[ProseFormatter] =
      if extension.contains(XmlMarkup.extension) then None
      else extension.flatMap(Markup.forExtension).flatMap(_.proseFormatter)
    formatter match
      case Some(prose) => SourceKind.Prose(prose)
      case None =>
        rootLocalName.flatMap(Markup.forElement) match
          case Some(markup) => SourceKind.Xml(markup)
          case None => SourceKind.Other
