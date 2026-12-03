package org.podval.tools.publish.page

enum ContentKind derives CanEqual:
  case TeiDocument, Entity, EntityLists, Collection, Store, Post, Directory, Note

object ContentKind:
  // Markup is what remains after document, entity, lists, and store.
  // Post then directory, so a collection store is not a post.
  def of(page: FullMarkupPage): ContentKind =
    page.doc match
      case Some(_: DocumentContent) => ContentKind.TeiDocument
      case Some(_: EntityContent) => ContentKind.Entity
      case Some(_: EntityListsContent) => ContentKind.EntityLists
      case Some(store: StoreContent) if store.isCollection => ContentKind.Collection
      case Some(_: StoreContent) => ContentKind.Store
      case _ if page.isPost => ContentKind.Post
      case _ if page.isDirectory => ContentKind.Directory
      case _ => ContentKind.Note
