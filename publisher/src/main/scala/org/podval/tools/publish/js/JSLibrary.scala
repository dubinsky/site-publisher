package org.podval.tools.publish.js

import org.podval.xml.Xml
import org.podval.xml.dsl.{*, given}

trait HeadContribution:
  def styleLinks: List[Xml.Element]

  def headScripts: List[Xml.Element]

abstract class JSLibrary extends HeadContribution:
  def cdn: String

  final protected def cdn(forCloudFlare: => String, forJsDelivr: => String): String =
    if JSLibrary.preferCloudFlare
    then forCloudFlare
    else forJsDelivr

  def stylesheet: Option[String] = None

  /** Stylesheet links. The default is one link from [[stylesheet]]. */
  def styleLinks: List[Xml.Element] =
    stylesheet.toList.map(path => link(rel := "stylesheet", href := JSLibrary.join(cdn, path)))

  def imports: List[String] = List.empty

  def inlineJs: Option[String] = None

  /** Inline script in `<head>` (e.g. apply a stored preference before paint). */
  def headInlineJs: Option[String] = None

  def isModule: Boolean = false

  def inlineBeforeImports: Boolean = false

  /** Script tags for this library (imports + inline, order from [[inlineBeforeImports]]). */
  final def scripts: List[Xml.Element] =
    val imports: List[Xml.Element] = this.imports.map: path =>
      script().externalJs(JSLibrary.join(cdn, path))

    val inlineJs: List[Xml.Element] = this.inlineJs.toList.map: code =>
      if isModule
      then script(typeAttr := "module").inlineJs(code)
      else script().inlineJs(code)

    if inlineBeforeImports
    then inlineJs ++ imports
    else imports ++ inlineJs

  /** Head inline script tags (`headInlineJs`); classic scripts, not `type=module`. */
  final def headScripts: List[Xml.Element] =
    headInlineJs.toList.map: code =>
      script().inlineJs(code)

object JSLibrary:
  def join(cdn: String, path: String): String =
    val base: String = cdn.stripSuffix("/")
    val rest: String = path.dropWhile(_ == '/')
    if base.isEmpty then s"/$rest" else s"$base/$rest"

  val preferCloudFlare: Boolean = true

  // search: https://cdnjs.com/
  val cloudFlare: String = "https://cdnjs.cloudflare.com/ajax/libs/"

  val jsDelivr: String = "https://cdn.jsdelivr.net/npm/"
