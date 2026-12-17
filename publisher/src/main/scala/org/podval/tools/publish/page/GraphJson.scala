package org.podval.tools.publish.page

import org.podval.tools.publish.path.{Path, UrlPath}
import org.podval.tools.publish.site.{Site, TransclusionEdge}
import org.podval.tools.publish.util.{Icon, Json}

final class GraphJson(site: Site) extends SyntheticAsset(site, GraphJson.path):
  override protected def iconDefault: Icon = Icon("share-nodes", Icon.Solid)

  override def textContent: String = GraphJson.emit(site)

object GraphJson:
  val path: Path = Path("graph").withExtension("json")
  val version: Int = 1
  private val warnNodes: Int = 1500

  // Declaration order is graph.json edge order: `link` before `transclude`.
  private enum EdgeKind derives CanEqual:
    case Link, Transclude

    def token: String = this match
      case Link => "link"
      case Transclude => "transclude"

  private enum NodeKind derives CanEqual:
    case Tei, Entity, EntityLists, Store, Post, Directory, Page

    def token: String = this match
      case Tei => "tei"
      case Entity => "entity"
      case EntityLists => "entity-lists"
      case Store => "store"
      case Post => "post"
      case Directory => "directory"
      case Page => "page"

  private final class Edge(
    val source: String,
    val target: String,
    val kind: EdgeKind
  )

  def emit(site: Site): String =
    val vertices: Seq[FullMarkupPage] = site.pages.pages.flatMap(asVertex).sortBy(idOf)
    val ids: Set[String] = vertices.map(idOf).toSet
    val edges: Seq[Edge] = (linkEdges(site, ids) ++ transcludeEdges(site, ids))
      .sortBy(e => (e.source, e.target, e.kind.ordinal))
    site.log.info(s"graph: ${vertices.size} nodes, ${edges.size} edges → $path")
    if vertices.size > warnNodes then
      site.log.warn(
        s"graph has ${vertices.size} nodes; layout will be slow; " +
          "exclude-path-prefixes (source paths) or leave graph off"
      )
    Json.obj(Seq(
      "version" -> version.toString,
      "nodes" -> Json.arr(vertices.map(nodeJson)),
      "edges" -> Json.arr(edges.map(edgeJson))
    ))

  private def asVertex(page: Page): Option[FullMarkupPage] =
    GraphOwner.included(page, page.site.config.graph.excludePathPrefixes)

  private def idOf(page: FullMarkupPage): String = UrlPath.encodePath(page.publishedPath.toString)

  private def kindOf(page: FullMarkupPage): NodeKind =
    ContentKind.of(page) match
      case ContentKind.TeiDocument => NodeKind.Tei
      case ContentKind.Entity => NodeKind.Entity
      case ContentKind.EntityLists => NodeKind.EntityLists
      case ContentKind.Collection => NodeKind.Store
      case ContentKind.Store => NodeKind.Store
      case ContentKind.Post => NodeKind.Post
      case ContentKind.Directory => NodeKind.Directory
      case ContentKind.Note => NodeKind.Page

  private def groupOf(page: FullMarkupPage): String =
    page.sourcePath.flatMap(_.path.headOption).getOrElse("")

  private def nodeJson(page: FullMarkupPage): String =
    val fields: Seq[(String, String)] = Seq(
      "id" -> Json.string(idOf(page)),
      "title" -> Json.string(page.title),
      "href" -> Json.string(idOf(page)),
      "kind" -> Json.string(kindOf(page).token),
      "group" -> Json.string(groupOf(page)),
      "tags" -> Json.arr(page.tags.map(Json.string))
    ) ++ NamedWindows.targetAttr(page).toList.map(name => "target" -> Json.string(name))
    Json.obj(fields)

  private def edgeJson(edge: Edge): String =
    Json.obj(Seq(
      "source" -> Json.string(edge.source),
      "target" -> Json.string(edge.target),
      "kind" -> Json.string(edge.kind.token)
    ))

  private def linkEdges(site: Site, ids: Set[String]): Seq[Edge] =
    val body: Seq[Edge] = site.backLinks.all.flatMap: link =>
      directed(link.from, link.to.page, EdgeKind.Link, ids)
    val categories: Seq[Edge] = site.categories.membership.flatMap: link =>
      directed(link.from, link.to, EdgeKind.Link, ids)
    (body ++ categories).distinctBy(key)

  private def transcludeEdges(site: Site, ids: Set[String]): Seq[Edge] =
    if !site.config.graph.includeTransclusions then Seq.empty
    else
      site.transclusions.all.flatMap: edge =>
        edge.target match
          case TransclusionEdge.Target.Ok(to, _) =>
            directed(edge.fromPage, to, EdgeKind.Transclude, ids)
          case _ =>
            None
      .distinctBy(key)

  private def directed(fromPage: Page, toPage: Page, kind: EdgeKind, ids: Set[String]): Option[Edge] =
    for
      from <- GraphOwner.of(fromPage)
      to <- GraphOwner.of(toPage)
      if from != to
      source = idOf(from)
      target = idOf(to)
      if ids.contains(source) && ids.contains(target)
    yield Edge(source, target, kind)

  private def key(edge: Edge): (String, String, EdgeKind) = (edge.source, edge.target, edge.kind)
