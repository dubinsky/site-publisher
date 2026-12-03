package org.podval.tools.publish.markup

import org.podval.metadata.Term

enum IndexLabel derives CanEqual:
  /** No usable `@ref`. Authored names or an entity-list title stay on the decoded index. */
  case NoLabel
  /** `@ref` is a catalog id, `@plural` is true, and this index has no authored names. */
  case PluralTerm(term: Term)
