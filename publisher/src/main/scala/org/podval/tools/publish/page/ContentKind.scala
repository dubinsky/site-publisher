package org.podval.tools.publish.page

enum ContentKind derives CanEqual:
  case TeiDocument, Entity, EntityLists, Collection, Store, Post, Directory, Note

object ContentKind:
  def of(page: FullMarkupPage): ContentKind =
    page.doc match
      case Some(_: DocumentContent) => ContentKind.TeiDocument
      case Some(_: EntityContent) => ContentKind.Entity
      case Some(_: EntityListsContent) => ContentKind.EntityLists
      case Some(_: CollectionContent) => ContentKind.Collection
      case Some(_: PlainStore) => ContentKind.Store
      case Some(_: MarkupContent) | Some(_: MalformedContent) | None =>
        if page.isPost then ContentKind.Post
        else if page.isDirectory then ContentKind.Directory
        else ContentKind.Note
