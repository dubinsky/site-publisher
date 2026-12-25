package org.podval.tools.publish.markup

import org.podval.xml.{CssClass, Xml, XmlAttribute, XmlElement}

/** Markup-neutral figure IR. CSS styles only these classes.
  * `<figure class="figure">`, optional `figcaption.figure-caption`. */
object Figure:
  object Class extends CssClass("figure")
  object CaptionClass extends CssClass("figure-caption")

  def is(element: Xml.Element): Boolean =
    element.isElement(XmlElement.Figure) && element.has(Class)

  def isCaption(element: Xml.Element): Boolean =
    element.isElement(XmlElement.Figcaption) && element.has(CaptionClass)

  def convert(
    element: Xml.Element,
    isSource: Xml.Element => Boolean
  )(build: Xml.Element => Xml.Element): Xml.Element =
    if !isSource(element) || is(element) then element
    else build(element)

  def make(caption: Option[String], body: Xml.Nodes): Xml.Element =
    make(caption.map(_.trim).filter(_.nonEmpty).map(Xml.text).toSeq, body)

  def make(caption: Xml.Nodes, body: Xml.Nodes): Xml.Element =
    val captionElement: Option[Xml.Element] =
      Option.when(caption.nonEmpty)(
        Xml.element(XmlElement.Figcaption).add(CaptionClass).setChildren(caption)
      )
    Xml
      .element(XmlElement.Figure)
      .add(Class)
      .setChildren(body.filterNot(_.isWhitespace) ++ captionElement.toSeq)

  def fromCaptions(
    element: Xml.Element,
    select: Xml.Nodes => Xml.Nodes
  ): Xml.Element =
    val children: Xml.Nodes = element.getChildren.filterNot(_.isWhitespace)
    val captions: Xml.Nodes = select(children)
    val body: Xml.Nodes = children.filterNot(node => captions.exists(_ eq node))
    val caption: Xml.Nodes = captions.flatMap: node =>
      node.asElement.fold(Seq(node))(_.getChildren.filterNot(_.isWhitespace).toSeq)
    make(caption, body).setId(element.xmlId)

  def normalize(element: Xml.Element): Xml.Element =
    if element.isElement(XmlElement.Figure) then
      val withClass: Xml.Element = if is(element) then element else element.add(Class)
      withClass.setChildren(withClass.getChildren.map(normalizeCaptionNode))
    else if element.isElement(XmlElement.P) then
      wrapStandaloneImage(element).getOrElse(element)
    else element

  private def normalizeCaptionNode(node: Xml.Node): Xml.Node =
    node.asElement match
      case Some(el) if el.isElement(XmlElement.Figcaption) && !el.has(CaptionClass) =>
        el.add(CaptionClass)
      case _ =>
        node

  // FlexMark (and HTML) wrap a block image in `<p>`. Title becomes figcaption.
  private def wrapStandaloneImage(paragraph: Xml.Element): Option[Xml.Element] =
    val children: Xml.Nodes = paragraph.getChildren.filterNot(_.isWhitespace)
    for
      only <- children.headOption.flatMap(_.asElement) if children.length == 1
      img <- standaloneImage(only)
    yield
      val (caption: Option[String], stripped: Xml.Element) = takeTitle(img)
      val body: Xml.Element =
        if only eq img then stripped
        else only.setChildren(only.getChildren.map: node =>
          if node.asElement.contains(img) then stripped else node
        )
      make(caption, Seq(body))

  /** The image itself, or the only image inside a link. */
  private def standaloneImage(element: Xml.Element): Option[Xml.Element] =
    if element.isElement(XmlElement.Img) then Some(element)
    else if element.isA then element.getChildren.filterNot(_.isWhitespace).toList.match
      case List(child) => child.asElement.filter(_.isElement(XmlElement.Img))
      case _ => None
    else None

  private def takeTitle(img: Xml.Element): (Option[String], Xml.Element) =
    val caption: Option[String] = img.getNonEmpty(XmlAttribute.Title)
    (caption, caption.fold(img)(_ => img.remove(XmlAttribute.Title)))
