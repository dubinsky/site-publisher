package org.podval.tools.publish.markup

import org.podval.metadata.Language
import org.podval.tools.publish.util.IdGenerator
import org.podval.xml.{Xml, XmlAttribute}

/** TEI `<gap reason quantity unit>` → hover tip with localized reason and extent. */
object TeiGap:
  val tip: Tip = Tip("gap")
  private object Converted extends XmlAttribute("data-gap-tip")

  def convert(
    element: Xml.Element,
    errorReporter: PageErrorReporter,
    tipIds: Option[IdGenerator] = None
  ): Xml.Element =
    if !element.isNamed("gap") || element.get(Converted).isDefined then element
    else
      given Language.Spec = errorReporter.languageSpec
      val reason: Option[String] = element.getNonEmpty("reason").map(TeiTerms.reason)
      val extent: Option[String] =
        element.getNonEmpty("quantity").map(q => TeiTerms.extent(q, element.getNonEmpty("unit")))
      val parts: Seq[String] = reason.toSeq ++ extent.toSeq
      if parts.isEmpty then element
      else tip.attachTip(
        element.set(Converted, "true"),
        Seq(Xml.text(parts.mkString(", "))),
        errorReporter.interfaceChrome,
        tipIds
      )
