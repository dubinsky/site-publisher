package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.path.{Path, UrlPath}
import org.podval.tools.publish.site.{Seo, Site}
import org.podval.tools.publish.util.Icon
import org.podval.tools.publish.markup.{Messages, TeiHtmlXmlWriterConfig}
import org.podval.xml.{Xml, XmlNs}
import org.podval.xml.dsl.{*, given}
import java.time.{Instant, OffsetDateTime}

// Note: finished by Grok ;)
object Feed:
  val path: Path = Path("feed").withExtension("xml")

  private val maxEntries: Int = 10

  def icon: Icon = Icon.rss

  def postsFeed(using Language.Spec): Xml.Element = a(
    className := "posts-feed",
    href := UrlPath.encodePath(Feed.path.toString),
    titleAttr := Messages.text("pages.rss"),
    aria("label") := Messages.text("pages.rss"),
    icon.html
  )

  // jekyll-feed `{% feed_meta %}`: autodiscovery `<link>` in `<head>`.
  def feedMeta(site: Site): Xml.Element = link(
    rel := "alternate",
    `type` := "application/atom+xml",
    titleAttr := site.config.title,
    href := site.https(UrlPath.encodePath(path.toString))
  )

final class Feed(site: Site) extends SyntheticXmlAsset(site, Feed.path):
  private given XmlNs = XmlNs(Some("http://www.w3.org/2005/Atom"))

  override protected def iconDefault: Icon = Feed.icon

  override def xmlContent: Xml.Element =
    val posts: List[Page] = site.posts.posts.take(Feed.maxEntries)
    val prologue: Seq[Xml.Element] = Seq(
      element("id", absoluteUrl(Feed.path)),
      element("title", site.config.title, typeAttr := "text"),
      element("subtitle", site.config.description),
      element("generator", Seo.generatorName, attr("uri") := Seo.generatorUrl),
      link(
        href := absoluteUrl(Feed.path),
        rel := "self",
        typeAttr := "application/atom+xml"
      ),
      link(
        href := site.https("/"),
        rel := "alternate",
        typeAttr := "text/html"
      ),
      element("updated", updated(posts)),
      element(
        "author",
        Seq(
          element("name", site.config.author),
          element("email", site.config.email)
        )
      )
    )

    val entries: List[Xml.Element] = posts.map(entry)
    element("feed", prologue, entries)
  
  private def entry(page: Page): Xml.Element =
    val url: String = absoluteUrl(page.publishedPath)
    val publishedAt: OffsetDateTime =
      page.publishedAt.getOrElse(site.toOffsetDateTime(Instant.now))
    val published: String = publishedAt.toString
    val updated: String = page.updatedAt.getOrElse(publishedAt).toString

    val title: Option[String] = Some(page.title)
    // Serialized HTML may contain undeclared names (`&nbsp;`); CDATA keeps the
    // Atom document well-formed without encoding those ampersands.
    element(
      "entry",
      Seq(
        element("title", page.title, typeAttr := "text"),
        link(
          href := url,
          rel := "alternate",
          typeAttr := "text/html",
          title.map(titleAttr := _)
        ),
        element("published", published),
        element("updated", updated),
        element("id", absoluteUrl(page.publishedPath.withoutHtml)),
        element("author", Seq(element("name", author(page))))
      ) ++
        tags(page).map(tag => element("category", attr("term") := tag)) ++
        page.description.map(text => element("summary", typeAttr := "html", Xml.cdata(text))).toSeq ++
        (page match
          case markupPage: MarkupPage => markupPage
            .markupContent
            .map(content => TeiHtmlXmlWriterConfig.render(content).trim)
            .map(html => element(
              "content",
              typeAttr := "html",
              attr("xml:base") := url,
              Xml.cdata(html)
            ))
          case _ => None
        ).toSeq
    )
  
  private def author(page: Page): String = page match
    case markup: MarkupPage => markup.author.getOrElse(site.config.author)
    case _ => site.config.author

  private def tags(page: Page): List[String] = page match
    case markup: MarkupPage => markup.tags
    case _ => List.empty

  // Latest entry `updatedAt`, or now when no entry has one.
  private def updated(posts: List[Page]): String =
    val latest: Option[OffsetDateTime] = posts.flatMap(_.updatedAt).reduceLeftOption((left, right) =>
      if left.toInstant.isBefore(right.toInstant) then right else left
    )
    latest.getOrElse(site.toOffsetDateTime(Instant.now)).toString

  private def absoluteUrl(path: Path): String = site.https(UrlPath.encodePath(path.toString))
