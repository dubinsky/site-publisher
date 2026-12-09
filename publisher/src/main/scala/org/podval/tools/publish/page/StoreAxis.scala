package org.podval.tools.publish.page

import org.podval.store.Selector
import org.podval.tools.publish.markup.StoreFile

/** A store `<by>`.
  * `Resolved` is a file name that is a selector term.
  * `Unknown` is a file name that is not a selector term.
  * `Bad` failed `StoreFile.parse`.
  * `Absent` is no `<by>`, or a selector that is empty after trim.
  */
enum StoreAxis derives CanEqual:
  case Absent
  case Resolved(file: StoreFile, selector: Selector)
  case Unknown(name: String)
  case Bad(text: String)

  def resolved: Option[Selector] = this match
    case Resolved(_, selector) => Some(selector)
    case Absent | Unknown(_) | Bad(_) => None
