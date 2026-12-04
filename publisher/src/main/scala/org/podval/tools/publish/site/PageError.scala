package org.podval.tools.publish.site

final class PageError(
  val sourcePath: Path,
  val kind: PageError.Kind,
  val detail: String,
  cause: Option[Throwable]
) extends Throwable(
  s"$kind: $detail ($sourcePath) ${cause.map(_.getMessage).getOrElse("")}",
  cause.orNull
)

object PageError:
  enum Kind(val label: String) derives CanEqual:
    case MalformedFrontMatter extends Kind("malformed frontmatter")
    case AmbiguousFrontMatter extends Kind("ambiguous frontmatter")
    case InvalidAsset extends Kind("invalid asset")
    case AmbiguousTitle extends Kind("ambiguous title")
    case MalformedXml extends Kind("malformed XML")
    case UnknownXml extends Kind("unknown XML")
    case FileName extends Kind("file name")
    case Duplicate extends Kind("duplicate")
    case NoId extends Kind("no id")
    case NoTitle extends Kind("no title")
    case NoDate extends Kind("no date")
    case Permalink extends Kind("permalink")
    case SelfLink extends Kind("spurious external link to this site")
    case BrokenLink extends Kind("broken external link")
    case Unresolved extends Kind("unresolved")
    case NotInStore extends Kind("not in store")
    case MissingAsset extends Kind("missing asset")
    case UnknownCitation extends Kind("unknown citation")
    case InvalidDate extends Kind("invalid date")
    case NoRef extends Kind("name without @ref")
    case BadLabel extends Kind("bad label")
    case UnresolvedHand extends Kind("unresolved hand")
    case Unclear extends Kind("unclear")
    case MisnamedEntity extends Kind("misnamed entity")
    case UnresolvedTransclusion extends Kind("unresolved transclusion")
    case TransclusionLoop extends Kind("transclusion loop")
    case UnknownFootnote extends Kind("unknown footnote")
    case OrphanFootnote extends Kind("orphan footnote")
    case FootnoteScopeConflict extends Kind("footnote scope conflict")
    case FootnoteNesting extends Kind("footnote nesting")
    case FootnoteCycle extends Kind("footnote cycle")
    case StoreCycle extends Kind("store cycle")
    case PlaceMap extends Kind("place map")
    case BadGeo extends Kind("bad geo")

    override def toString: String = label

    /** Fragment id on `/errors.html` (`NoRef` → `no-ref`). */
    final def id: String =
      productPrefix
        .replaceAll("([a-z])([A-Z])", "$1-$2")
        .toLowerCase

  export Kind.*

  val all: List[Kind] = Kind.values.toList
