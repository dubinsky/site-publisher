package org.podval.tools.publish.site

import org.podval.tools.publish.markup.PageErrorKind
import org.scalatest.funsuite.AnyFunSuite

final class PageErrorSpec extends AnyFunSuite:
  test("Kind ids are kebab-case product prefixes and all is the enum values") {
    assert(PageErrorKind.NoRef.id == "no-ref")
    assert(PageErrorKind.MalformedFrontMatter.id == "malformed-front-matter")
    assert(PageErrorKind.FootnoteScopeConflict.id == "footnote-scope-conflict")
    assert(PageErrorKind.BadGeo.id == "bad-geo")
    assert(PageErrorKind.UnknownAxis.id == "unknown-axis")
    assert(PageErrorKind.UnknownPageType.id == "unknown-page-type")
    assert(PageErrorKind.all == PageErrorKind.values.toList)
    assert(PageErrorKind.all.map(_.id).distinct.size == PageErrorKind.all.size)
    assert(PageErrorKind.all.forall(_.id.nonEmpty))
  }
