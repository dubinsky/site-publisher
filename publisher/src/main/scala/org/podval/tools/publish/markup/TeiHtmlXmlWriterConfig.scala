package org.podval.tools.publish.markup

import org.podval.xml.{HtmlXmlWriterConfig, XmlWriterConfig}

/** Page HTML.
 *
 * TEI `choice` and its readings are phrasing. A line break inside them is a visible space, so a
 * letter written against an abbreviation stays against it. Those names stay out of
 * `HtmlXmlWriterConfig`: that config is HTML only.
 */
val TeiHtmlXmlWriterConfig: XmlWriterConfig = HtmlXmlWriterConfig.copy(
  unStack = HtmlXmlWriterConfig.unStack ++ Set(
    "choice", "expan", "sic", "corr", "orig", "reg"
  )
)
