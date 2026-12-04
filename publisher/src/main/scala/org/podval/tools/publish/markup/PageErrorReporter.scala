package org.podval.tools.publish.markup

import org.podval.metadata.Language

trait PageErrorReporter:
  def error(
    kind: PageErrorKind,
    message: String,
    cause: Option[Throwable] = None
  ): Unit

  def languageSpec: Language.Spec = Language.English.toSpec

  def teiDefaultCalendarIsJulian: Boolean = false

  def pageType: PageType = PageType.Manuscript

  /** Interface `lang` and `dir` when the document language differs from the site.
    * Stamped on `a.pb`, `span.pb`, and on editorial hover tips: date, gap, unclear, hand,
    * and a footnote that has no `xml:lang`.
    * Silent has none, so those nodes stay unstamped. */
  def interfaceChrome: Option[(String, String)] = None

object PageErrorReporter:
  object Silent extends PageErrorReporter:
    override def error(
      kind: PageErrorKind,
      message: String,
      cause: Option[Throwable] = None
    ): Unit = ()
