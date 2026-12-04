package org.podval.tools.publish.page

import org.podval.metadata.TermCatalog

object StoreAxis:
  def resolvedId(terms: TermCatalog, raw: String): String =
    terms.forName(raw).map(_.id).getOrElse(raw)

  def isCase(terms: TermCatalog, raw: String): Boolean =
    terms.forName(raw).exists(_.id == "case")
