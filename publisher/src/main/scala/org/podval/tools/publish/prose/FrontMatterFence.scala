package org.podval.tools.publish.prose

import org.podval.tools.publish.page.FrontMatter

object FrontMatterFence:
  def withoutFence(source: String): Either[ProseFailure, (String, String)] =
    FrontMatter.fence(source) match
      case FrontMatter.FenceScan.UnclosedToml =>
        Left(ProseFailure.Malformed("unclosed-front-matter"))
      case FrontMatter.FenceScan.Closed(fence) =>
        Right((fence.rawPrefix, fence.body))
      case FrontMatter.FenceScan.Absent =>
        Right(("", source))
