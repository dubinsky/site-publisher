package org.podval.tools.publish.markup

import org.podval.metadata.Term

enum IndexLabel derives CanEqual:
  /** No `@ref`, and `@plural` is false. Authored names or an entity-list title stay. */
  case NoLabel
  /** `@ref` is a catalog id, `@plural` is true, and this index has no authored names. */
  case PluralTerm(term: Term)
  /** `@ref` and `@plural` are not a usable pair. `detail` is the bad-label sentence. */
  case Rejected(detail: String)
