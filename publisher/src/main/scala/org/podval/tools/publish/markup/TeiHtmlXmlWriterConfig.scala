package org.podval.tools.publish.markup

import org.podval.xml.{HtmlXmlWriterConfig, XmlWriterConfig}

/** Page HTML.
 *
 * TEI `choice` and its readings are phrasing. A line break inside them is a visible space, so a
 * letter written against an abbreviation stays against it. Those names stay out of
 * `HtmlXmlWriterConfig`: that config is HTML only.
 */
object TeiHtmlXmlWriterConfig extends XmlWriterConfig(
  preformat = HtmlXmlWriterConfig.preformat,
  rawText = HtmlXmlWriterConfig.rawText,
  stack = HtmlXmlWriterConfig.stack,
  unStack = HtmlXmlWriterConfig.unStack ++ Set(
    "choice", "expan", "sic", "corr", "orig", "reg"
  ),
  nest = HtmlXmlWriterConfig.nest,
  break = HtmlXmlWriterConfig.break,
  cling = HtmlXmlWriterConfig.cling,
  selfClose = HtmlXmlWriterConfig.selfClose,
  selfCloseEmpty = HtmlXmlWriterConfig.selfCloseEmpty,
  stick = HtmlXmlWriterConfig.stick
)
