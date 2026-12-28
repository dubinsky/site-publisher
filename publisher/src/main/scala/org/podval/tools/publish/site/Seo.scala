package org.podval.tools.publish.site

import org.podval.metadata.Language
import org.podval.tools.publish.markup.{LanguageCode, Messages}
import org.podval.tools.publish.page.{ArchivePath, CitationRecord, FacsimilePage, MarkupPage, Page, PageHeader, StoreTree}
import org.podval.tools.publish.path.{Path, UrlPath}
import org.podval.tools.publish.util.Json
import org.podval.xml.Xml
import org.podval.xml.dsl.{*, given}

object Seo:
  val generatorName: String = "Podval Site Publisher"
  val generatorUrl: String = "https://github.com/dubinsky/site-publisher"

  def schemaType(page: Page): String =
    if isHome(page) then "WebSite"
    else if isArticle(page)
    then "BlogPosting"
    else "WebPage"

  def isArticle(page: Page): Boolean = page.date.isDefined || page.isPost

  def head(page: MarkupPage): Seq[Xml.Element] =
    val site: Site = page.site
    val displayTitle: String = page.displayTitle
    val desc: String = description(page)
    val url: String = canonical(page)
    val published: Option[String] = page.publishedAt.map(_.toString)
    val modified: Option[String] = page.updatedAt.map(_.toString)
    val article: Boolean = isArticle(page)
    val documentCode: LanguageCode = documentLanguage(page)
    // A home chunk TOC has a subject and showsCitation false. It keeps the site author.
    // Zotero copies this tag when no Highwire author was set.
    val cited: Option[CitationRecord] =
      if PageHeader.showsCitation(page) then
        PageHeader.citationSubject(page).map(CitationRecord.of)
      else None
    val authorMetas: Seq[Xml.Element] = cited match
      case Some(fields) => fields.authors.map(creator => meta(name := "author", contentAttr := creator))
      case None => Seq(meta(name := "author", contentAttr := author(page)))
    val authorValue: Option[String] = cited match
      case Some(fields) if fields.authors.nonEmpty => Some(creatorsJson(fields.authors))
      case Some(_) => None
      case None => Some(person(author(page)))
    val citationMetas: Seq[Xml.Element] = cited.toSeq.flatMap(citationMeta)
    val image: Option[String] = socialImage(page)

    List(
      Some(title(documentTitle(page, displayTitle))),
      Some(meta(name := "generator", contentAttr := s"$generatorName ($generatorUrl)")),
      Option.when(page.noindex)(meta(name := "robots", contentAttr := "noindex")),
      Some(meta(attr("property") := "og:title", contentAttr := displayTitle))
    ).flatten ++ authorMetas ++ List(
      Some(meta(attr("property") := "og:locale", contentAttr := ogLocale(documentCode))),
      Some(meta(name := "description", contentAttr := desc)),
      Some(meta(attr("property") := "og:description", contentAttr := desc)),
      Some(meta(name := "twitter:description", contentAttr := desc)),
      Some(link(rel := "canonical", href := url)),
      Some(meta(attr("property") := "og:url", contentAttr := url)),
      Some(meta(attr("property") := "og:site_name", contentAttr := site.config.title)),
      Some(meta(attr("property") := "og:type", contentAttr := (if article then "article" else "website"))),
      Option.when(article)(published).flatten.map(t =>
        meta(attr("property") := "article:published_time", contentAttr := t)
      ),
      Option.when(article)(modified).flatten.map(t =>
        meta(attr("property") := "article:modified_time", contentAttr := t)
      ),
      image.map(src => meta(attr("property") := "og:image", contentAttr := src)),
      Some(meta(name := "twitter:card", contentAttr := (if image.isDefined then "summary_large_image" else "summary"))),
      Some(meta(name := "twitter:title", contentAttr := displayTitle)),
      image.map(src => meta(name := "twitter:image", contentAttr := src)),
      Some(script(typeAttr := "application/ld+json", jsonLd(
        page = page,
        url = url,
        desc = desc,
        authorValue = authorValue,
        published = published,
        modified = modified
      )))
    ).flatten ++ citationMetas ++ hreflang(page)

  /** Full set, including self, only when another reading exists. `x-default` is the unsuffixed page. */
  private def hreflang(page: MarkupPage): Seq[Xml.Element] =
    page.site.pages.alternates.cluster(page).filter(_.others.nonEmpty).toSeq.flatMap: cluster =>
      cluster.members.map: member =>
        val code: String = documentLanguage(member.page).code
        link(rel := "alternate", attr("hreflang") := code, href := canonical(member.page))
      :+ link(rel := "alternate", attr("hreflang") := "x-default", href := canonical(cluster.original.page))

  private def documentLanguage(page: Page): LanguageCode =
    page.source.flatMap(_.documentLanguage).getOrElse(
      page.site.language.code.getOrElse(LanguageCode.catalog(Language.English))
    )

  private def isHome(page: Page): Boolean =
    page.path.path == Seq(Path.indexSegment) ||
      page.site.pages.configuredHome.exists(_.path == page.path)

  private def documentTitle(page: Page, display: String): String =
    val siteTitle: String = page.site.config.title
    if isHome(page) || display == siteTitle then siteTitle
    else
      val enriched: String = page match
        case fac: FacsimilePage =>
          given Language.Spec = page.site.languageSpec
          val docLabel: String = collectionDocumentLabel(fac.document, fac.document.displayTitle)
          Messages.text("format.facsimileTitle", "title" -> docLabel)
        case _ =>
          collectionDocumentLabel(page, display)
      s"$enriched | $siteTitle"

  private def collectionDocumentLabel(page: Page, fallback: String): String =
    if !PageHeader.isCollector(page) || !StoreTree.isCollectionDocument(page) then fallback
    else
      val ancestors: String = ArchivePath.joinCrumbs(ArchivePath.visibleAncestors(page))
      if ancestors.isEmpty then fallback
      else
        val label: String =
          if fallback == page.titleFromPath || fallback == page.path.fileName
          then ArchivePath.crumbLabel(page)
          else fallback
        s"$label — $ancestors"

  private def description(page: Page): String =
    page.description.getOrElse(page.site.config.description)

  private def author(page: MarkupPage): String =
    page.author.getOrElse(page.site.config.author)

  def canonical(page: Page): String =
    val path: String = CollectionAliases.canonicalPath(
      page.publishedPath,
      page.site.pages.collectionAliasEntries
    ).written
    page.site.https(UrlPath.encodePath(path))

  private def socialImage(page: MarkupPage): Option[String] =
    page.frontMatter.image.orElse(page.site.config.image).map(imageUrl(page.site, _))

  private def imageUrl(site: Site, raw: String): String =
    if raw.startsWith("http://") || raw.startsWith("https://") then UrlPath.encodeAbsolute(raw)
    else site.https(UrlPath.encodePath(if raw.startsWith("/") then raw else s"/$raw"))

  private def ogLocale(code: LanguageCode): String =
    val authored: String = code.authored.replace('-', '_')
    if authored.contains('_') then authored
    else code match
      case LanguageCode.Known(language, _) => defaultTerritory(language)
      case LanguageCode.Raw(token) if token.equalsIgnoreCase("en") => "en_US"
      case LanguageCode.Raw(token) => token

  private def defaultTerritory(language: Language): String = language match
    case Language.English => "en_US"
    case Language.Russian => "ru_RU"
    case Language.Polish => "pl_PL"
    case Language.French => "fr_FR"
    case Language.German => "de_DE"
    case Language.Lithuanian => "lt_LT"
    case Language.Hebrew => "he_IL"
    case Language.Swedish => "sv_SE"
    case Language.Latin => "la"
    case Language.Yiddish => "yi"

  private def citationMeta(fields: CitationRecord): Seq[Xml.Element] =
    def tag(metaName: String, value: String): Xml.Element =
      meta(name := metaName, contentAttr := value)
    Seq(
      fields.title.map(tag("citation_title", _)),
      fields.url.map(tag("citation_public_url", _)),
      fields.language.map(tag("citation_language", _)),
      fields.publisher.map(tag("citation_publisher", _)),
    ).flatten ++
      fields.authors.map(tag("citation_author", _)) ++
      fields.date.toSeq.map(tag("citation_date", _)) ++
      Option(fields.itemType).filter(_.nonEmpty).toSeq.map(tag("z:itemType", _)) ++
      fields.archiveLocation.toSeq.map(tag("z:archiveLocation", _))

  private def person(name: String): String =
    Json.obj(Seq("@type" -> Json.string("Person"), "name" -> Json.string(name)))

  private def creatorsJson(names: Seq[String]): String = names match
    case Seq(one) => person(one)
    case many => Json.arr(many.map(person))

  private def jsonLd(
    page: MarkupPage,
    url: String,
    desc: String,
    authorValue: Option[String],
    published: Option[String],
    modified: Option[String]
  ): String =
    val kind: String = schemaType(page)
    val fields: List[(String, String)] = List(
      Some("@context" -> Json.string("https://schema.org")),
      Some("@type" -> Json.string(kind)),
      Some("url" -> Json.string(url)),
      Some("name" -> Json.string(page.displayTitle)),
      Some("headline" -> Json.string(page.displayTitle)),
      Some("description" -> Json.string(desc)),
      authorValue.map("author" -> _),
      Some("publisher" -> Json.obj(Seq(
        "@type" -> Json.string("Organization"),
        "name" -> Json.string(page.site.config.title)
      ))),
      published.map("datePublished" -> Json.string(_)),
      modified.map("dateModified" -> Json.string(_)),
      Option.when(kind == "BlogPosting")(
        "mainEntityOfPage" -> Json.obj(Seq("@type" -> Json.string("WebPage"), "@id" -> Json.string(url)))
      )
    ).flatten
    Json.obj(fields)
