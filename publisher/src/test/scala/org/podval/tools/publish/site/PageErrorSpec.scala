package org.podval.tools.publish.site

import org.scalatest.funsuite.AnyFunSuite

final class PageErrorSpec extends AnyFunSuite:
  test("Kind ids are kebab-case product prefixes and all is the enum values") {
    assert(PageError.NoRef.id == "no-ref")
    assert(PageError.MalformedFrontMatter.id == "malformed-front-matter")
    assert(PageError.FootnoteScopeConflict.id == "footnote-scope-conflict")
    assert(PageError.BadGeo.id == "bad-geo")
    assert(PageError.all == PageError.Kind.values.toList)
    assert(PageError.all.map(_.id).distinct.size == PageError.all.size)
    assert(PageError.NoRef eq PageError.Kind.NoRef)
    assert(PageError.all.forall(_.id.nonEmpty))
  }
