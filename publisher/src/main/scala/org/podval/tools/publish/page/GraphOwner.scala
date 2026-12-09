package org.podval.tools.publish.page

import org.podval.tools.publish.site.{ExcludePrefix, Path}
import scala.annotation.tailrec

object GraphOwner:
  @tailrec
  def of(page: Page): Option[FullMarkupPage] = page match
    case a: Alias => of(a.real)
    case f: FullMarkupPage => Some(f)
    case c: ChunkedMarkupPage => Some(c.markupPage)
    case fac: FacsimilePage => Some(fac.document)
    case pdf: PdfPage => Some(pdf.markupPage)
    case _ => None

  def included(page: Page, excludePathPrefixes: Seq[ExcludePrefix]): Option[FullMarkupPage] =
    of(page).filter(_ == page).filter: owner =>
      owner.sourcePath.isDefined &&
        !(owner.isDirectory && !owner.hasSyntheticContent) &&
        !owner.sourcePath.exists(source => Path.excludedBy(excludePathPrefixes, source))
