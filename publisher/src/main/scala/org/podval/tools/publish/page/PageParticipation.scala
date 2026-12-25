package org.podval.tools.publish.page

/** How a page sits in the directory listing, leaf indexes, and path absorption.
  * Each case is one combination the publisher actually builds. */
enum PageParticipation derives CanEqual:
  /** Scan-created, or a synthetic page that does not consume a file. */
  case Unlisted
  case Listed
  /** Listed page that absorbs markup prose at its path. */
  case ListedProse
  /** Leaf index that absorbs any markup at its path. */
  case LeafIndex
  /** Leaf index that also installs a short alias. */
  case LeafAlias
  /** Leaf index with a short alias that absorbs markup prose. */
  case LeafAliasProse

  def listedInDirectory: Boolean = this match
    case Listed | ListedProse => true
    case Unlisted | LeafIndex | LeafAlias | LeafAliasProse => false

  def leafIndex: Boolean = this match
    case LeafIndex | LeafAlias | LeafAliasProse => true
    case Unlisted | Listed | ListedProse => false

  def leafAlias: Boolean = this match
    case LeafAlias | LeafAliasProse => true
    case Unlisted | Listed | ListedProse | LeafIndex => false

  def absorption: PageParticipation.Absorption = this match
    case Unlisted | Listed | LeafAlias => PageParticipation.Absorption.None
    case LeafIndex => PageParticipation.Absorption.AnyMarkup
    case ListedProse | LeafAliasProse => PageParticipation.Absorption.MarkupProse

object PageParticipation:
  /** `AnyMarkup` and `MarkupProse` are handled by `Pages.absorbAtPath`. */
  enum Absorption derives CanEqual:
    /** Scan-created, or a synthetic page that does not consume a file. */
    case None
    case AnyMarkup
    case MarkupProse

  val default: PageParticipation = Unlisted
