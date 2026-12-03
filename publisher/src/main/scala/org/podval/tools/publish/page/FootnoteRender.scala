package org.podval.tools.publish.page

/** Full page and chunk each pass their own reporters and flags. Not `Footnote.finish`. */
enum FootnoteRender derives CanEqual:
  case FullPage
  case Chunk
