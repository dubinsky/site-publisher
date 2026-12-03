package org.podval.tools.publish.markup

import org.podval.metadata.Term
import zio.blocks.schema.Schema

enum IndexLabel derives CanEqual:
  /** No usable `@ref`. Authored names or an entity-list title stay on the decoded index. */
  case NoLabel
  /** `@ref` is a catalog id, `@plural` is true, and this index has no authored names. */
  case PluralTerm(term: Term)

object IndexLabel:
  // StoreIndex derivation still needs a field schema. The field is transient.
  given schema: Schema[IndexLabel] = Schema[Unit].transform(
    to = _ => throw IllegalArgumentException("IndexLabel is transient"),
    from = _ => ()
  )
