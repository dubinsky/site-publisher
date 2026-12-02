package org.podval.tools.publish.site

import org.podval.metadata.Language

trait PageErrorReporter:
  def error(
    kind: PageError.Kind,
    message: String,
    cause: Option[Throwable] = None
  ): Unit

  def languageSpec: Language.Spec = Language.English.toSpec

  def teiDefaultCalendarIsJulian: Boolean = false

  /** Interface `lang` and `dir` when the document language differs from the site.
    * Stamped on `a.pb`, `span.pb`, and on editorial hover tips: date, gap, unclear, hand,
    * and a footnote that has no `xml:lang`.
    * Silent has none, so those nodes stay unstamped. */
  def interfaceChrome: Option[(String, String)] = None

object PageErrorReporter:
  object Silent extends PageErrorReporter:
    override def error(
      kind: PageError.Kind,
      message: String,
      cause: Option[Throwable] = None
    ): Unit = ()
  