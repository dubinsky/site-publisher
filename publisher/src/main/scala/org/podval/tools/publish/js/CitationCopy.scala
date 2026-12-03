package org.podval.tools.publish.js

object CitationCopy extends JSLibrary:
  override def cdn: String = ""

  override def imports: List[String] = List("assets/js/citation.js")
