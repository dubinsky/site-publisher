package org.podval.tools.publish.page

import org.podval.tools.publish.js.{CitationCopy, Cytoscape, FacsimileAside, FacsimileCss, GraphCss, Search, SearchCss}
import org.podval.tools.publish.path.Path
import org.podval.tools.publish.site.Site
import org.podval.tools.publish.util.Files

final class EmbeddedAsset(site: Site, path: Path) extends SyntheticAsset(site, path):
  override def textContent: String = Files.readResource(EmbeddedAsset.resourcesBase + path.toString)

object EmbeddedAsset:
  def embeddedAssets(site: Site): List[EmbeddedAsset] = resourcesList.map(EmbeddedAsset(site, _))
  
  val mainStyleSheet: String = "/assets/css/style.css"

  /** Cascade imported by `style.css`. Viewer sheets `graph.css`, `facsimile.css`, and `search.css` stay page-linked. */
  private[publish] val importedStyleSheets: List[String] =
    List("tokens", "base", "chrome", "facsimile-aside", "prose", "tei", "print")

  // Note: it is not worth it writing JAR walker to "discover" a handful of resources ;)
  private val resourcesBase: String = "/org/podval/tools/publish/site"
  private[publish] val resourcesList: List[Path] =
    (importedStyleSheets :+ "style")
      .map(name => Path("assets", "css", name).withExtension("css")) ++
    List(GraphCss.stylesheet.get, FacsimileCss.stylesheet.get, SearchCss.stylesheet.get).map(Path.fromHref) ++
    List(Cytoscape.scriptPath, Search.scriptPath, FacsimileAside.scriptPath, CitationCopy.scriptPath)
      .map(Path.fromHref)
