package org.podval.tools.publish.page

import org.podval.tools.publish.markup.Apparatus
import org.scalatest.funsuite.AnyFunSuite
import scala.util.Using
import java.nio.charset.StandardCharsets

final class ApparatusSpec extends AnyFunSuite:
  test("apparatus setting names are the prefixed tokens, in menu order") {
    assert(
      List(Apparatus.Add, Apparatus.Del, Apparatus.See).map(_.settingName) ==
        List("apparatus-add", "apparatus-del", "apparatus-see")
    )
    val path: String = "/org/podval/tools/publish/site/siteSettings.js"
    val stream = getClass.getResourceAsStream(path)
    assert(stream != null, s"missing classpath resource $path")
    val script: String =
      Using.resource(stream)(in => new String(in.readAllBytes(), StandardCharsets.UTF_8))
    assert(script.contains("""getAttribute("data-apparatus-names")"""))
    assert("""apparatusNames\s*=""".r.findFirstIn(script).isEmpty)
    assert(script.contains("""getAttribute("data-apparatus-kinds")"""))
  }
