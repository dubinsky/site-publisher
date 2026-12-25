package org.podval.tools.publish.site

import org.podval.tools.publish.markup.PageErrorKind
import org.podval.tools.publish.path.Path
import org.scalatest.funsuite.AnyFunSuite

final class PageErrorSpec extends AnyFunSuite:
  test("Kind ids are kebab-case product prefixes and all is the enum values") {
    assert(PageErrorKind.NoRef.id == "no-ref")
    assert(PageErrorKind.MalformedFrontMatter.id == "malformed-front-matter")
    assert(PageErrorKind.FootnoteScopeConflict.id == "footnote-scope-conflict")
    assert(PageErrorKind.BadGeo.id == "bad-geo")
    assert(PageErrorKind.UnknownAxis.id == "unknown-axis")
    assert(PageErrorKind.UnknownPageType.id == "unknown-page-type")
    assert(PageErrorKind.MissingBibliography.id == "missing-bibliography")
    assert(PageErrorKind.InvalidAttribute.id == "invalid-attribute")
    assert(PageErrorKind.NotUtf8.id == "not-utf8")
    assert(PageErrorKind.all == PageErrorKind.values.toList)
    assert(PageErrorKind.all.map(_.id).distinct.size == PageErrorKind.all.size)
    assert(PageErrorKind.all.forall(_.id.nonEmpty))
  }

  test("message is the logged sentence, with the cause text when a cause is present") {
    val path: Path = Path(Seq("bad"), Some("md"))
    val withCause: PageError = PageError(
      path,
      PageErrorKind.MalformedXml,
      "malformed XML (Markdown)",
      Some("Input length = 1")
    )
    val without: PageError = withCause.copy(causeMessage = None)
    assert(withCause.message == "malformed XML: malformed XML (Markdown) (/bad.md) Input length = 1")
    assert(without.message == "malformed XML: malformed XML (Markdown) (/bad.md)")
  }
