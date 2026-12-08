package org.podval.tools.publish.page

import org.podval.store.Selector

/** A store `<by>`. `Unknown` is a file name that is not a term. `Absent` is no `<by>`. */
enum StoreAxis derives CanEqual:
  case Absent
  case Resolved(selector: Selector)
  case Unknown(name: String)

  def resolved: Option[Selector] = this match
    case Resolved(selector) => Some(selector)
    case Absent | Unknown(_) => None
