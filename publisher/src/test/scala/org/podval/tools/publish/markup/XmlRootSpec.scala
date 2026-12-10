package org.podval.tools.publish.markup

import org.scalatest.funsuite.AnyFunSuite

final class XmlRootSpec extends AnyFunSuite:
  test("of classifies registered roots and rejects unknown names") {
    assert(XmlRoot.of("TEI").contains(XmlRoot.Tei))
    assert(XmlRoot.of("store").contains(XmlRoot.Store))
    assert(XmlRoot.of("collection").contains(XmlRoot.Store))
    assert(XmlRoot.of("entityLists").contains(XmlRoot.EntityList))
    assert(XmlRoot.of("person").contains(XmlRoot.Entity(EntityKind.Person)))
    assert(XmlRoot.of("place").contains(XmlRoot.Entity(EntityKind.Place)))
    assert(XmlRoot.of("org").contains(XmlRoot.Entity(EntityKind.Organization)))
    Seq(
      "article", "book", "chapter", "appendix", "part", "set", "preface", "refentry", "topic"
    ).foreach: name =>
      assert(XmlRoot.of(name).contains(XmlRoot.DocBook), name)
    assert(XmlRoot.of("project").isEmpty)
    assert(XmlRoot.of("section").isEmpty)
  }
