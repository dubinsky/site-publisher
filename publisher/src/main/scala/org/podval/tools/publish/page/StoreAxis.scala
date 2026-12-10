package org.podval.tools.publish.page

import org.podval.store.Selector
import org.podval.tools.publish.markup.StoreFile

/** A store `<by>`. `Unknown` is a parsed `StoreFile` that is not a term. `Bad` failed `StoreFile.parse` and is not an omitted axis. */
enum StoreAxis derives CanEqual:
  case Absent
  case Resolved(file: StoreFile, selector: Selector)
  case Unknown(file: StoreFile)
  case Bad(text: String)

  def resolved: Option[Selector] = this match
    case Resolved(_, selector) => Some(selector)
    case Absent | Unknown(_) | Bad(_) => None
