package org.podval.tools.publish.site

import org.podval.tools.publish.markup.Apparatus
import org.podval.tools.publish.page.{DocumentContent, FacsimilePages, FullMarkupPage, LocalFeatures,
  MarkupPage, NodeFeatures, PageContent, PageSource, StoreTree, TransclusionExpand}
import org.podval.tools.publish.path.Path

private[publish] final class ReaderFeatures(
  val glossary: Boolean,
  val citation: Boolean,
  val choice: Boolean,
  val transclusion: Boolean,
  val facsimile: Boolean,
  private val apparatusSet: Set[Apparatus]
):
  def union(other: ReaderFeatures): ReaderFeatures = ReaderFeatures(
    glossary || other.glossary,
    citation || other.citation,
    choice || other.choice,
    transclusion || other.transclusion,
    facsimile || other.facsimile,
    apparatusSet.union(other.apparatusSet)
  )

  def terms: Boolean = glossary || citation
  def inText: Boolean = terms || choice
  def layout: Boolean = transclusion || facsimile
  /** Menu order. `data-apparatus-kinds` is the tokens of this list. Not `data-apparatus`. */
  def apparatus: List[Apparatus] =
    List(Apparatus.Add, Apparatus.Del, Apparatus.See).filter(apparatusSet.contains)

private[publish] object ReaderFeatures:
  val empty: ReaderFeatures =
    ReaderFeatures(false, false, false, false, false, Set.empty)

  def detect(site: Site): ReaderFeatures =
    var detected: ReaderFeatures = ReaderFeatures.empty
    var transclusion: Boolean = site.transclusions.all.exists: edge =>
      edge.target match
        case TransclusionEdge.Target.Ok(_, _) => true
        case _ => false
    var facsimile: Boolean = false

    def absorb(content: PageContent): Unit =
      val local: LocalFeatures = content.localFeatures
      val page: MarkupPage = content.source.page
      // A collection document publishes the cells instead of teiHeader. Anything else keeps the header.
      val collectionDocument: Boolean = StoreTree.isCollectionDocument(page)
      val tree: NodeFeatures =
        if collectionDocument then local.published else local.published.union(local.teiHeaderOnly)
      val nodes: NodeFeatures =
        if !collectionDocument then tree
        else content.doc match
          case document: DocumentContent => tree.union(document.headerFeatures)
          case _ => tree
      val citation: Boolean = nodes.citations.exists: candidate =>
        site.pages.resolve(candidate.href, candidate.kind, page, Some(content.source.sourcePath)).exists: link =>
          val hostContent: Option[PageContent] =
            if link.isIntrapage then Some(content) else link.page.content
          val gloss: Boolean = link.fragment.exists: fragment =>
            hostContent.exists(_.glossaryDefinitions.contains(fragment.id))
          val bibl: Boolean = link.fragment.exists: fragment =>
            hostContent.exists(_.bibliographyDefinitions.contains(fragment.id))
          !gloss && bibl
      detected = detected.union(ReaderFeatures(
        glossary = local.glossary,
        citation = citation,
        choice = nodes.choice,
        transclusion = false,
        facsimile = false,
        apparatusSet = nodes.apparatus
      ))

    /** `transclusionsToo` is false for full-page content and for every footnote body, and true for every
      * other markup page, for inline-list prose, and for store prose. Footnote bodies stay false even when the
      * tree is true: one flag for the tree and its notes would count a transclusion that exists only in a footnote.
      */
    def noteTransclusions(content: PageContent, transclusionsToo: Boolean): Unit =
      val from: MarkupPage = content.source.page
      val containing: Path = content.source.sourcePath
      if TransclusionExpand.hasInlined(content.xml, from, transclusionsToo, containing) then
        transclusion = true
      content.footnotes.values.foreach: footnote =>
        footnote.nodes.foreach: node =>
          node.asElement.foreach: element =>
            if TransclusionExpand.hasInlined(element, from, transclusionsToo = false, containing) then
              transclusion = true

    def absorbMarkup(page: MarkupPage, transclusionsToo: Boolean): Unit =
      page.content.foreach: content =>
        absorb(content)
        noteTransclusions(content, transclusionsToo)
      def absorbProse(source: PageSource): Unit =
        val prose: PageContent = source.content
        absorb(prose)
        noteTransclusions(prose, transclusionsToo = true)
      page.inlineListProse.foreach(absorbProse)
      page.storeProse.foreach(absorbProse)

    site.pages.pages.foreach:
      case page: FullMarkupPage =>
        if FacsimilePages.needed(page) then facsimile = true
        absorbMarkup(page, transclusionsToo = false)
      case page: MarkupPage =>
        absorbMarkup(page, transclusionsToo = true)
      case _ =>

    detected.union(ReaderFeatures(
      glossary = false,
      citation = false,
      choice = false,
      transclusion = transclusion,
      facsimile = facsimile,
      apparatusSet = Set.empty
    ))
