package org.podval.tools.publish.js

import org.podval.tools.publish.markup.LanguageClass

object Pele extends JSLibrary:
  val version: String = "1.8.0"

  override def isModule: Boolean = true

  override def inlineJs: Some[String] = Some:
    val pele: String = Js.quote(JSLibrary.join(cdn, "pele.js"))
    s"""import { mount } from $pele;
       |document.querySelectorAll("code.${LanguageClass.mermaidClass}").forEach(function (el) {
       |  mount(el, el.textContent);
       |});
       |""".stripMargin

  // Pele is published on npm, not cdnjs, so there is no CloudFlare URL to prefer.
  override def cdn: String = s"${JSLibrary.jsDelivr}pele@$version/dist"
