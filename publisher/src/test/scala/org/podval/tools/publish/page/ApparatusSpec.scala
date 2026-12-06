package org.podval.tools.publish.page

import org.podval.tools.publish.markup.Apparatus
import org.scalatest.funsuite.AnyFunSuite
import scala.util.Using
import java.nio.charset.StandardCharsets

final class ApparatusSpec extends AnyFunSuite:
  test("siteSettings.js apparatusNames is apparatus- plus the tokens, in menu order") {
    val path: String = "/org/podval/tools/publish/site/siteSettings.js"
    val stream = getClass.getResourceAsStream(path)
    assert(stream != null, s"missing classpath resource $path")
    val script: String =
      Using.resource(stream)(in => new String(in.readAllBytes(), StandardCharsets.UTF_8))
    val declared: Option[String] =
      """apparatusNames\s*=\s*\[([^\]]*)\]""".r.findFirstMatchIn(script).map(_.group(1))
    assert(declared.isDefined, "apparatusNames array is missing")
    val names: List[String] =
      """"([^"]*)"""".r.findAllMatchIn(declared.get).map(_.group(1)).toList
    assert(names == List(Apparatus.Add, Apparatus.Del, Apparatus.See).map(kind => s"apparatus-${kind.token}"))
  }
