package org.podval.tools.publish.js

object CitationCopy extends JSLibrary:
  val scriptPath: String = "/assets/js/citation.js"

  override def cdn: String = ""

  override def imports: List[String] = List(scriptPath)
