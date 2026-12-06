package org.podval.tools.publish.page

import org.podval.metadata.TermCatalog
import org.podval.store.Selector

enum ResolvedAxis derives CanEqual:
  /** Selector term. `selector.id` is `Term.id`, not the authored token. */
  case Known(selector: Selector)
  case Raw(id: String)

object ResolvedAxis:
  def resolve(terms: TermCatalog, raw: String): ResolvedAxis =
    terms.forName(raw) match
      case Some(term) =>
        ResolvedAxis.Known(Selector(term.id, term.names))
      case None =>
        ResolvedAxis.Raw(raw)
