package org.podval.tools.publish.js

object FacsimileAside extends JSLibrary:
  override def cdn: String = ""

  override def imports: List[String] = List("assets/js/facsimile-aside.js")
