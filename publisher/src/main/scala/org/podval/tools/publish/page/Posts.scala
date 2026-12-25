package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.markup.{Messages, PageErrorKind}
import org.podval.tools.publish.path.{Path, UrlPath}
import org.podval.tools.publish.site.Site
import org.podval.tools.publish.util.{Icon, Ignore}
import org.podval.xml.Xml
import org.podval.xml.dsl.{*, given}
import java.time.LocalDate
import java.time.format.DateTimeParseException

final case class PostName(date: LocalDate, title: Option[String])

object PostName:
  def parse(stem: String): Either[String, PostName] =
    if stem.length < 10 then Left("Date is too short")
    else localDate(stem.take(10).trim).flatMap: date =>
      val rest: String = stem.drop(10)
      if rest.isEmpty then Right(PostName(date, None))
      else if !rest.startsWith("-") then Left("Date must be followed by '-' or the end of the name")
      else
        val title: String = rest.drop(1).trim
        Right(PostName(date, Option.when(title.nonEmpty)(title)))

private def localDate(text: String): Either[String, LocalDate] =
  try Right(LocalDate.parse(text))
  catch case error: DateTimeParseException =>
    Left(Option(error.getMessage).getOrElse(error.getClass.getName))

object Posts:
  def path(date: LocalDate, title: String): Path = Path(
    f"${date.getYear}%04d",
    f"${date.getMonthValue}%02d",
    f"${date.getDayOfMonth}%02d",
    title
  )

  def date(path: Path): Option[LocalDate] =
    if path.path.length != 4 then None
    else localDate(s"${path.path(0)}-${path.path(1)}-${path.path(2)}").toOption

final class Posts(site: Site) extends SyntheticMarkupPage(site, Path("posts").html):
  override def participation: PageParticipation = PageParticipation.Listed

  override def titleDefault: String =
    given Language.Spec = site.languageSpec
    Messages.text("pages.posts")

  override protected def descriptionDefault: Option[String] =
    given Language.Spec = site.languageSpec
    Some(Messages.text("pages.postsAll"))
  override protected def iconDefault: Icon = Icon.envelope

  private var postsVar: Option[List[Page]] = None

  def posts: List[Page] = postsVar.getOrElse:
    val computed: List[Page] = site
      .pages
      .pages
      .filter(page => page.isPost && !page.isAlias)
      .filterNot(page => page.isDirectory && page.source.isEmpty)
      .sortBy(_.date)
      .reverse
    postsVar = Some(computed)
    computed

  def pageSize: Option[Int] = site.config.paginatePosts.map(_.value)

  def pager: Seq[Page] = this +: paged

  lazy val paged: Seq[PagedMarkupPage] =
    pageSize.fold(Seq.empty): size =>
      val total: Int = PagedList.batchCount(posts.size, size)
      (2 to total).map(i => PagedMarkupPage(this, i, i.toString))

  override def next: Option[Page] = paged.headOption.orElse(super.next)

  override def pagerNext: Option[Page] = paged.headOption

  override protected def syntheticContent: Xml.Element = batchContent(1)

  def batchContent(pageIndex: Int): Xml.Element =
    given Language.Spec = site.languageSpec
    val size: Int = pageSize.getOrElse(Int.MaxValue)
    val batch: Seq[Page] = PagedList.slice(posts, pageIndex, size)
    val total: Int = pageSize.fold(1)(PagedList.batchCount(posts.size, _))
    div(className := "home",
      //      h1(className := "page-heading", page.title)
      div(className := "post-list-heading-row",
        h2(className := "post-list-heading", Messages.text("pages.posts")),
        Feed.postsFeed
      ),
      ul(className := "post-list", batch.map(post =>
        li(
          span(className := "post-meta", post.date.map(_.toShortString(site.language.locale)).getOrElse("")),
          h3(className := "post-link", post.ref()),
          post.description.map(text => p(className := "post-excerpt", text))
        )
      )),
      Option.when(total > 1)(PagedList.nav(pageIndex, total, postPageHref))
    )

  private def postPageHref(index: Int): String =
    val written: String =
      if index <= 1 then path.toString
      else path.add(index.toString).html.toString
    UrlPath.encodePath(written)

  private def postsDirectoryName: String = Ignore.postsDirectoryName
  private def draftsDirectoryName: Option[String] = site.draftsDirectoryName
  private def dailyNotesDirectory: Option[Seq[String]] = site.dailyNotesDirectory

  def isDirectoryEmptiedOut(directoryPath: Seq[String]): Boolean =
    dailyNotesDirectory.contains(directoryPath) ||
      (directoryPath.length == 1 && (
        postsDirectoryName == directoryPath.head ||
        draftsDirectoryName.contains(directoryPath.head)
      ))

  def path(sourcePath: Path): Option[(Path, LocalDate)] =
    def inDirectory(name: String): Boolean = sourcePath.path.head == name

    val isPost: Boolean = inDirectory(postsDirectoryName) || draftsDirectoryName.exists(inDirectory)
    val isDaily: Boolean = dailyNotesDirectory.exists: segments =>
      sourcePath.path.startsWith(segments) && sourcePath.path.length > segments.length

    if !isPost && !isDaily then None else
      val fileName: String = sourcePath.fileName
      PostName.parse(fileName) match
        case Left(failure) =>
          site.error(
            sourcePath,
            PageErrorKind.FileName,
            s"Post and daily note names must start with date: $fileName ($failure)"
          )
          None
        case Right(parsed) =>
          val titleString: String = parsed.title.getOrElse("")
          val title: String = if titleString.nonEmpty then titleString else DirectoryPage.fileName
          val dailiesMixedWithPosts: Boolean = dailyNotesDirectory.contains(Seq(postsDirectoryName))
          val published: Option[Path] =
            if dailiesMixedWithPosts then Some(Posts.path(parsed.date, title))
            else if isPost && titleString.isEmpty then
              site.error(
                sourcePath,
                PageErrorKind.FileName,
                s"Post must have title: $fileName"
              )
              None
            else if isDaily && titleString.nonEmpty then
              site.error(
                sourcePath,
                PageErrorKind.FileName,
                s"Daily note can not have title: $fileName"
              )
              None
            else Some(Posts.path(parsed.date, title))
          published.map(path => (path, parsed.date))
