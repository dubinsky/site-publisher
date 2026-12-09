package org.podval.tools.publish.page

import org.podval.store.Selector
import org.podval.tools.publish.markup.StoreFile

/** A store `<by>`. `Unknown` is a file name that is not a selector term. `Absent` is no `<by>`. */
enum StoreAxis derives CanEqual:
  case Absent
  case Resolved(file: StoreFile, selector: Selector)
  case Unknown(name: String)

  def resolved: Option[Selector] = this match
    case Resolved(_, selector) => Some(selector)
    case Absent | Unknown(_) => None
