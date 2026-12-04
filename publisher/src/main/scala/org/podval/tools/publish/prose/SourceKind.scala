package org.podval.tools.publish.prose

enum SourceKind[+M] derives CanEqual:
  case Prose(formatter: ProseFormatter)
  case Xml(markup: M)
  case XmlUnclassified
  case Other

object SourceKind:
  private val proseForExtension: Map[String, ProseFormatter] = Map(
    "md" -> MarkdownProse,
    "markdown" -> MarkdownProse,
    "adoc" -> AsciiDocProse,
    "asciidoc" -> AsciiDocProse
  )

  def classify[M](
    extension: Option[String],
    rootLocalName: Option[String] = None,
    markupForElement: String => Option[M] = (_: String) => None,
    xmlExtension: String = "xml"
  ): SourceKind[M] =
    val formatter: Option[ProseFormatter] =
      if extension.contains(xmlExtension) then None
      else extension.flatMap(proseForExtension.get)
    formatter match
      case Some(prose) => SourceKind.Prose(prose)
      case None if extension.contains(xmlExtension) =>
        rootLocalName.flatMap(markupForElement).fold(SourceKind.XmlUnclassified)(SourceKind.Xml(_))
      case None =>
        rootLocalName.flatMap(markupForElement).fold(SourceKind.Other)(SourceKind.Xml(_))
