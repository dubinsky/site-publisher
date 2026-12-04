package org.podval.tools.publish.js

object FacsimileAside extends JSLibrary:
  val scriptPath: String = "/assets/js/facsimile-aside.js"

  override def cdn: String = ""

  override def imports: List[String] = List(scriptPath)
