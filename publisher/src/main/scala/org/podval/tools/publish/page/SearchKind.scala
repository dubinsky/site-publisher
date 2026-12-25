package org.podval.tools.publish.page

import org.podval.tools.publish.util.NamedToken

enum SearchKind extends NamedToken derives CanEqual:
  case Document, Name, Note, Collection
