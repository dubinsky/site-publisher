package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.js
import org.podval.tools.publish.markup.Messages
import org.podval.tools.publish.path.Path
import org.podval.tools.publish.site.Site
import org.podval.tools.publish.util.Icon
import org.podval.xml.Xml
import org.podval.xml.dsl.{*, given}

final class SearchPage(site: Site) extends SyntheticMarkupPage(site, Path("search").html):
  override def participation: PageParticipation = PageParticipation.LeafAlias

  override def titleDefault: String =
    given Language.Spec = site.languageSpec
    Messages.text("nav.search")

  override protected def iconDefault: Icon = Icon("magnifying-glass", Icon.Solid)

  override def pageHeader: Option[Xml.Element] = Some(PageHeader.of(this))

  override protected def extraLibraries: List[js.JSLibrary] = List(js.SearchCss, js.Search)

  override protected def syntheticContent: Xml.Element =
    given Language.Spec = site.languageSpec
    val body: Xml.Element = div(
      id := "site-search",
      attr("data-type-query") := Messages.text("search.typeQuery"),
      attr("data-none") := Messages.text("search.none"),
      attr("data-load-failed") := Messages.text("search.loadFailed"),
      // search.js replaces {n} in both. The value is that token, not a count.
      attr("data-count") := Messages.text("search.count", "n" -> "{n}"),
      attr("data-overflow") := Messages.text("search.overflow", "n" -> "{n}"),
      p(id := "site-search-status", className := "site-search-status", aria("live") := "polite"),
      element(
        "form",
        className := "site-search-filters",
        attr("action") := "/search",
        attr("method") := "get",
        role := "search",
        filter(site.terms.heading("year"), "year"),
        filter(site.terms.heading("archive"), "archive"),
        filter(site.terms.heading("language"), "lang")
      ),
      element("ol", id := "site-search-hits", className := "site-search-hits")
    )
    SearchKind.values.foldLeft(body): (element, kind) =>
      val label: String = kind match
        case SearchKind.Collection => Messages.text("search.kind.collection")
        case other => site.terms.word(other.token)
      element.set(s"data-kind-${kind.token}", label)

  private def filter(caption: String, name: String)(using Language.Spec): Xml.Element =
    label(
      s"$caption ",
      element(
        "select",
        attr("name") := name,
        option(Messages.text("search.all"))
      )
    )
