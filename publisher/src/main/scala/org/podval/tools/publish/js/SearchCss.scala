package org.podval.tools.publish.js

object SearchCss extends JSLibrary:
  override def cdn: String = ""
  override val stylesheet: Some[String] = Some("/assets/css/search.css")
