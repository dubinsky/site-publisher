package org.podval.tools.publish.site

import org.podval.metadata.Language
import org.podval.tools.publish.markup.Messages
import org.podval.tools.publish.page.MarkupPage
import org.podval.xml.Xml
import org.podval.xml.dsl.{*, given}

/** Incoming-link section: a heading and a list. Category members keep `Page.pageList`. */
private[site] object IncomingSection:
  def html(
    page: MarkupPage,
    cssClass: String,
    headingKey: String
  )(items: => Seq[Xml.Element]): Option[Xml.Element] =
    if page.hasSyntheticContent && !page.isDirectory then None
    else
      val list: Seq[Xml.Element] = items
      Option.when(list.nonEmpty):
        given Language.Spec = page.site.languageSpec
        page.withInterfaceLang(div(
          className := cssClass,
          h3(Messages.text(headingKey)),
          ul(list)
        ))
