package org.podval.tools.publish.page

import org.podval.tools.publish.site.Site
import java.text.Collator

/** Title order in the site language. Equal titles keep file-id order, then published path. */
object PageOrder:
  def byTitle(pages: Seq[Page]): Seq[Page] =
    if pages.isEmpty then pages
    else pages.sorted(using ordering(pages.head))

  def ordering(sample: Page): Ordering[Page] =
    byName(sample.site, _.title)

  def byName(site: Site, nameOf: Page => String): Ordering[Page] =
    val order: Collator = siteCollator(site)
    new Ordering[Page]:
      def compare(a: Page, b: Page): Int =
        val byName: Int = order.compare(nameOf(a), nameOf(b))
        if byName != 0 then byName
        else
          val byFile: Int = fileId(a).compareTo(fileId(b))
          if byFile != 0 then byFile
          else a.publishedPath.toString.compareTo(b.publishedPath.toString)

  def sortByTitle[A](site: Site, items: Seq[A], titleOf: A => String, tieOf: A => String): Seq[A] =
    val order: Collator = siteCollator(site)
    items.sortWith: (a, b) =>
      val byTitle: Int = order.compare(titleOf(a), titleOf(b))
      if byTitle != 0 then byTitle < 0 else tieOf(a) < tieOf(b)

  def fileId(page: Page): String =
    page.sourcePath.map(_.fileName).getOrElse(page.path.fileName)

  private def siteCollator(site: Site): Collator =
    val result: Collator = Collator.getInstance(site.language.locale)
    result.setStrength(Collator.TERTIARY)
    result
