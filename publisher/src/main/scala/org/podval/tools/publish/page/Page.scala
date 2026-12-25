package org.podval.tools.publish.page

import org.podval.metadata.Names
import org.podval.tools.publish.markup.{EntityKind, FrontMatter, LanguageCode, PageErrorKind}
import org.podval.tools.publish.path.{FileName, Path}
import org.podval.tools.publish.site.{CollectionAliases, Site}
import org.podval.tools.publish.util.{Date, Http, Icon}
import org.podval.xml.{Xml, XmlElement}
import org.podval.xml.dsl.{*, given}
import java.io.File
import java.net.URI
import java.time.{Instant, LocalDate, OffsetDateTime}

private[publish] final case class StoreName(lexicon: String, label: String)

abstract class Page(
  val site: Site,
  /** Four paths. There is no fifth URL type.
    * - `path` — file written under the target directory (`targetFile`).
    * - `sourcePath` — authored file, when there is one. Absent on a pure synthetic.
    *   `Posts.path` can make it differ from `path`: the written path changes during the scan.
    * - `publishedPath` — public href: the written path of `real`.
    *   Alias prefixes stay inbound. They are not substituted into emitted hrefs.
    * - `real` — alias target. `Alias.real` unwraps. Every other page is `this`.
    * `Pages.rewriteRequest` is the inverse for the local server and the Worker: inbound URL to the written `path`
    * (alias prefix, then `/alias/facsimile/P`, then store-tree resolve).
    * Archive-path text (`ArchivePath` crumb labels, Cite, backlink group headings) is not any of these URLs.
    */
  val path: Path
) derives CanEqual:
  lazy val names: Names = StoreTree.namesOf(this)

  // Identity intern for `StoreTree.node`. Path equality must not key this (`Stores.indexOf` uses `eq`).
  private[page] var nodeSlot: Option[StoreTree.PageNode] = None

  final override def equals(obj: Any): Boolean = obj.asInstanceOf[Matchable] match
    case that: Page => this.path == that.path
    case _ => false

  final override def hashCode(): Int = path.hashCode()

  final override def toString: String =
    val source: String = sourcePath match
      case Some(sourcePath) if sourcePath.path != path.path  => s" ($sourcePath)"
      case _ => ""

    s"${getClass.getSimpleName} $path$source"

  def write(): Unit

  def uri: URI = URI(
    "http",
    null,
    Http.localhost,
    site.httpServerPort,
    path.toString,
    null,
    null
  )
  
  final def targetFile: File = path.file(site.outputDirectory)

  /** Public href. The four path names are on `path`. */
  final def publishedPath: Path = real.path

  /** Encoded public href. Directory form when [[CollectionAliases.canonicalPath]] uses it. */
  final def publicHref(fragment: Option[String] = None, query: Option[String] = None): String =
    site.publicHref(publishedPath, fragment, query)

  final def publicPath: String =
    CollectionAliases.canonicalPath(publishedPath, site.pages.collectionAliasEntries).written

  final def noindex: Boolean =
    path.toString == "/errors.html" ||
      (path.toString == "/404.html" && source.isEmpty) ||
      frontMatter.noindex

  def up: Option[Page] = parent

  /** Directory segments that contain this page, after empty selector hops.
    * Empty means the site root. Not cached: hops are known only after `Pages.resolveStores`.
    */
  private[page] def containingDirectory: Seq[String] =
    val raw: Seq[String] =
      if isDirectory && path.path.length > 1 then path.path.init.init
      else if !isDirectory && path.path.nonEmpty then path.path.init
      else Seq.empty
    skipSelectorHops(raw)

  @scala.annotation.tailrec
  private def skipSelectorHops(directory: Seq[String]): Seq[String] =
    if directory.nonEmpty && site.pages.isSelectorHop(directory) then skipSelectorHops(directory.init)
    else directory

  // Not lazy: selector hops are known only after `Pages.resolveStores`.
  def parent: Option[DirectoryPage] =
    val directory: Seq[String] = containingDirectory
    if directory.isEmpty then None
    else site.pages.getOrAddDirectory(
      Path(directory :+ DirectoryPage.fileName *).html,
      sourcePath.getOrElse(path)
    )

  final def isAlias: Boolean = this.isInstanceOf[Alias]

  def real: Page = this

  def participation: PageParticipation = PageParticipation.default

  final def listedInDirectory: Boolean = participation.listedInDirectory

  final def leafIndex: Boolean = participation.leafIndex

  /** `#fragment` survives when this page's generated ids are not in the file.
    * Empty content is a separate clause in `Pages.resolve` and stays there.
    * One-list catalogs are ordinary full pages, so the check lives here, not on a subclass.
    */
  def keepUnauthoredFragment: Boolean =
    doc.flatMap(_.asEntityLists).exists: lists =>
      EntityLists.kept(lists.index, site.pages.pages).length == 1

  final def asFullMarkupPage: Option[FullMarkupPage] = this match
    case page: FullMarkupPage => Some(page)
    case _ => None

  final def isDirectory: Boolean = this.isInstanceOf[DirectoryPage]

  final def isEntityList: Boolean = this.isInstanceOf[EntityListPage]

  def source: Option[PageSource] = None

  // Note: not final: overridden in AssetWithSourcePath
  def sourcePath: Option[Path] = source.map(_.sourcePath)

  final def fileName: String =
    sourcePath.map(_.fileName).getOrElse(path.fileName)

  /** Do not parse `path.fileName` when a source exists: `2020-10-23-photo` and `photo` are different bases. */
  final def parsedFileName: FileName =
    source.map(_.fileName).getOrElse(FileName(fileName))

  final def isReading: Boolean = parsedFileName.reading
  final def isTranslation: Boolean = parsedFileName.lang.isDefined
  final def baseName: String = parsedFileName.base

  /** The `+reg` sibling of this page, same extension and parent. A reading has none. */
  final def readingOf: Option[MarkupPage] =
    sourcePath.filter(_ => !parsedFileName.reading).flatMap: source =>
      val readingPath: Path =
        Path(source.path.init :+ (parsedFileName.stem + FileName.readingSuffix), source.extension)
      site.pages.pages.collectFirst:
        case candidate: MarkupPage if candidate.sourcePath.contains(readingPath) => candidate

  /** The sibling this reading transcribes. Not the translation's unsuffixed original. */
  final def originalOfReading: Option[Page] =
    sourcePath.filter(_ => parsedFileName.reading).flatMap: source =>
      val originalPath: Path =
        Path(source.path.init :+ parsedFileName.transcribed.stem, source.extension)
      site.pages.pages.find(_.sourcePath.contains(originalPath))

  final def content: Option[PageContent] = source.map(_.content)
  final def content[A](f: PageContent => Option[A]): Option[A] = content.flatMap(f)
  final def doc: Option[Content] = content.map(_.doc)
  final def store: Option[StoreContent] = doc.flatMap(_.asStore)
  
  private[publish] def frontMatter: FrontMatter = content.fold(FrontMatter.absent)(_.frontMatter)

  // Only the page whose path Posts.path just built. A post: true page keeps front matter.
  private var storedPostDate: Option[LocalDate] = None

  private[publish] def rememberPostDate(day: LocalDate): Unit =
    storedPostDate = Some(day)

  final lazy val postDate: Option[LocalDate] = storedPostDate.orElse(Posts.date(path))

  // `_posts` path, `post: true`, or absolute permalink `/YYYY/MM/DD/title`.
  final def isPost: Boolean =
    postDate.isDefined || frontMatter.posting != FrontMatter.Post.No || permalinkPostDate.isDefined

  final def date: Option[Date] =
    postDate.map(Date.Local(_))
      .orElse(content(_.frontMatter.date))
      .orElse(permalinkPostDate.map(Date.Local(_)))

  private def permalinkPostDate: Option[LocalDate] =
    frontMatter.permalink.flatMap(Posts.date)

  final def dateModified: Option[Date] = content(_.frontMatter.modifiedTime)
  final def dateModifiedGit: Option[Instant] = sourcePath.flatMap(site.git.modificationDate)

  /** `date` as an RFC 3339 instant in the site zone. */
  final def publishedAt: Option[OffsetDateTime] = date.map(Date.toOffsetDateTime(_, site.zone))

  /** Front matter `modified_time`, else the git commit time, else [[publishedAt]]. */
  final def updatedAt: Option[OffsetDateTime] =
    dateModified.map(Date.toOffsetDateTime(_, site.zone))
      .orElse(dateModifiedGit.map(site.toOffsetDateTime))
      .orElse(publishedAt)

  final def title: String =
    entityDisplayName
    .orElse(content(_.authoredTitle))
    .getOrElse(titleDefault)

  def titleDefault: String = titleFromPath
  def titleFromPath: String = path.fileName

  /** Directory listing label: store `name: title` when the child is a store; first TEI name for an entity. */
  final def listTitle: String =
    entityDisplayName.orElse(StoreTree.storeName(this).map(_.label)).getOrElse:
      doc.flatMap(_.listTitle).fold(title)(StoreTree.label(this, _))

  final def pageAnchor(
    label: Option[String],
    extraClass: Option[String] = None,
    icon: Option[Xml.Element] = None
  ): Xml.Element =
    a(
      className := "page-ref",
      extraClass.map(extra => className += extra),
      href := publicHref(),
      NamedWindows.targetAttr(this).map(name => target := name),
      icon,
      label
    )

  final def listRef(cls: Option[String] = None): Xml.Element =
    pageAnchor(Some(listTitle), extraClass = cls, icon = Some(this.icon.html))

  final def description: Option[String] = content(_.frontMatter.description).orElse(descriptionDefault)
  protected def descriptionDefault: Option[String] = None

  final def icon: Icon = frontMatterIcon.getOrElse(iconDefault)
  private def frontMatterIcon: Option[Icon] = frontMatter
    .icon
    .map(icon => Icon(icon, frontMatter.iconStyle.getOrElse(Icon.Regular)))

  protected def iconDefault: Icon

  final def entityKind: Option[EntityKind] = doc.flatMap(_.entityKind)

  final def entityRole: Option[String] = doc.flatMap(_.entityRole)

  final def entityDisplayName: Option[String] = doc.flatMap(_.entityDisplayName)
  
  final def ref(
    cls: Option[String] = None,
    withTitle: Boolean = true,
    withIcon: Boolean = true,
    icon: Option[Icon] = None
  ): Xml.Element =
    pageAnchor(
      label = Option.when(withTitle)(real.title),
      extraClass = cls,
      icon = Option.when(withIcon)(icon.getOrElse(this.icon).html)
    )

  final def navRef(icon: Icon, label: String): Xml.Element =
    val link: Xml.Element = pageAnchor(
      label = None,
      extraClass = Some("nav-item"),
      icon = Some(icon.html(ariaHidden = true))
    ).set("title", label).set("aria-label", label)
    link.setChildren(link.getChildren :+ Xml.element(XmlElement.Span).addClass("nav-label").setText(label))

object Page:
  def pageList(pages: Seq[Page], cls: Option[String] = None): Xml.Element = ul(
    className := "page-list",
    pages.map(page => li(page.ref(cls = cls)))
  )

  /** After the scan. The reading's file code, before the site fallback, must equal the original's. */
  def reportReadings(site: Site): Unit =
    site.pages.pages.foreach:
      case reading: MarkupPage if reading.isReading =>
        reading.sourcePath.foreach: source =>
          // languageCode loads content, which fills the file language used below.
          val _ = reading.languageCode
          reading.originalOfReading match
            case Some(original: MarkupPage) =>
              val _ = original.languageCode
              reportReadingLanguage(site, reading, original, source)
            case _ =>
              site.error(source, PageErrorKind.FileName, s"no original for ${sourceFile(source)}")
      case _ =>

  private def reportReadingLanguage(
    site: Site,
    reading: MarkupPage,
    original: MarkupPage,
    source: Path
  ): Unit =
    if !reading.source.exists(_.languageDisagrees) then
      val left: Option[LanguageCode] = reading.source.flatMap(_.fileLanguage)
      val right: Option[LanguageCode] = original.source.flatMap(_.fileLanguage)
      if left.map(_.code) != right.map(_.code) then
        site.error(
          source,
          PageErrorKind.FileName,
          s"Wrong language in ${sourceFile(source)}: ${left.fold("")(_.code)} != ${right.fold("")(_.code)}"
        )

  private def sourceFile(source: Path): String =
    source.fileName + source.extensionString
