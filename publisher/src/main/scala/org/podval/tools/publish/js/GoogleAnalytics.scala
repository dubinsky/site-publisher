package org.podval.tools.publish.js

import java.net.URLEncoder
import java.nio.charset.StandardCharsets

// https://support.google.com/tagmanager/answer/14842164
// https://support.google.com/analytics/answer/14171598?hl=en
final class GoogleAnalytics(id: String) extends JSLibrary:
  override def cdn: String = "https://www.googletagmanager.com/gtag"

  override def imports: List[String] =
    List("js?id=" + URLEncoder.encode(id, StandardCharsets.UTF_8))

  override def inlineJs: Some[String] = Some:
    val quotedId: String = Js.quote(id)
    s"""window.dataLayer = window.dataLayer || [];
       |function gtag(){window.dataLayer.push(arguments);}
       |gtag('js', new Date());
       |gtag('config', $quotedId);
       |""".stripMargin
