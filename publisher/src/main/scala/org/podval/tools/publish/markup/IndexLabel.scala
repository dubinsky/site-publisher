package org.podval.tools.publish.markup

import org.podval.metadata.Term

enum IndexLabel derives CanEqual:
  /** No `@ref`, and `@plural` is false. Authored names or an entity-list title stay. */
  case NoLabel
  /** `@ref` is a catalog id, `@plural` is true, and this index has no authored names. */
  case PluralTerm(term: Term)
  /** Not a catalog plural. `detail` is the bad-label text; authored names stay. */
  case Rejected(detail: String)
