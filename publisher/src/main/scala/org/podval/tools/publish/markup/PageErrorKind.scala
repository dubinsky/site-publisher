package org.podval.tools.publish.markup

import java.util.Locale

/** Ids are the kebab-case of the case name (`MalformedXml` → `malformed-xml`). Do not rename cases. */
enum PageErrorKind(val label: String) derives CanEqual:
  case MalformedFrontMatter extends PageErrorKind("malformed frontmatter")
  case AmbiguousFrontMatter extends PageErrorKind("ambiguous frontmatter")
  case InvalidAsset extends PageErrorKind("invalid asset")
  case AmbiguousTitle extends PageErrorKind("ambiguous title")
  case MalformedXml extends PageErrorKind("malformed XML")
  case NotUtf8 extends PageErrorKind("not UTF-8")
  case UnknownXml extends PageErrorKind("unknown XML")
  case FileName extends PageErrorKind("file name")
  case Duplicate extends PageErrorKind("duplicate")
  case NoId extends PageErrorKind("no id")
  case NoTitle extends PageErrorKind("no title")
  case NoDate extends PageErrorKind("no date")
  case Permalink extends PageErrorKind("permalink")
  case SelfLink extends PageErrorKind("spurious external link to this site")
  case BrokenLink extends PageErrorKind("broken external link")
  case InconclusiveLink extends PageErrorKind("inconclusive external link")
  case Unresolved extends PageErrorKind("unresolved")
  case NotInStore extends PageErrorKind("not in store")
  case MissingAsset extends PageErrorKind("missing asset")
  case UnknownCitation extends PageErrorKind("unknown citation")
  case InvalidDate extends PageErrorKind("invalid date")
  case NoRef extends PageErrorKind("name without @ref")
  case BadLabel extends PageErrorKind("bad label")
  case UnresolvedHand extends PageErrorKind("unresolved hand")
  case Unclear extends PageErrorKind("unclear")
  case MisnamedEntity extends PageErrorKind("misnamed entity")
  case UnresolvedTransclusion extends PageErrorKind("unresolved transclusion")
  case TransclusionLoop extends PageErrorKind("transclusion loop")
  case UnknownFootnote extends PageErrorKind("unknown footnote")
  case OrphanFootnote extends PageErrorKind("orphan footnote")
  case FootnoteScopeConflict extends PageErrorKind("footnote scope conflict")
  case FootnoteNesting extends PageErrorKind("footnote nesting")
  case FootnoteCycle extends PageErrorKind("footnote cycle")
  case StoreCycle extends PageErrorKind("store cycle")
  case PlaceMap extends PageErrorKind("place map")
  case BadGeo extends PageErrorKind("bad geo")
  case UnknownAxis extends PageErrorKind("unknown axis")
  case UnknownPageType extends PageErrorKind("unknown page type")
  case MissingBibliography extends PageErrorKind("missing bibliography")
  case UnknownQuery extends PageErrorKind("unknown query")
  case InvalidAttribute extends PageErrorKind("invalid attribute")

  override def toString: String = label

  /** Fragment id on `/errors.html` (`NoRef` → `no-ref`). */
  final def id: String =
    productPrefix
      .replaceAll("([a-z])([A-Z])", "$1-$2")
      .toLowerCase(Locale.ROOT)

object PageErrorKind:
  val all: List[PageErrorKind] = PageErrorKind.values.toList
