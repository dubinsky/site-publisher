package org.podval.tools.publish.util

import org.scalatest.funsuite.AnyFunSuite

final class IconSpec extends AnyFunSuite:
  test("Icon.html hides decorative icons from assistive technology by default") {
    assert(Icon.rss.html.get("aria-hidden").contains("true"))
    assert(Icon.gear.html.get("aria-hidden").contains("true"))
    assert(Icon.tag.html.get("aria-hidden").contains("true"))
    assert(Icon.images.html.get("aria-hidden").contains("true"))
    assert(Icon.brand("github").html.get("aria-hidden").contains("true"))
  }
