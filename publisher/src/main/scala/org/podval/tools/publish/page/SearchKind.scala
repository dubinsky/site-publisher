package org.podval.tools.publish.page

enum SearchKind derives CanEqual:
  case Document, Name, Note, Collection

  def token: String = this match
    case Document => "document"
    case Name => "name"
    case Note => "note"
    case Collection => "collection"
