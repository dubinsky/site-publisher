package org.podval.tools.publish.markup

enum XmlRoot derives CanEqual:
  case Store
  case EntityList
  case Tei
  case Entity(kind: EntityKind)
  case DocBook

object XmlRoot:
  enum TeiFileRoot(val localName: String) derives CanEqual:
    case Document extends TeiFileRoot("TEI")
    case Store extends TeiFileRoot("store")
    case Collection extends TeiFileRoot("collection")
    case EntityLists extends TeiFileRoot("entityLists")

    def bucket: XmlRoot = this match
      case Document => XmlRoot.Tei
      case TeiFileRoot.Store | Collection => XmlRoot.Store
      case EntityLists => XmlRoot.EntityList

  enum DocBookRoot(val localName: String) derives CanEqual:
    case Article extends DocBookRoot("article")
    case Book extends DocBookRoot("book")
    case Chapter extends DocBookRoot("chapter")
    case Appendix extends DocBookRoot("appendix")
    case Part extends DocBookRoot("part")
    case Set extends DocBookRoot("set")
    case Preface extends DocBookRoot("preface")
    case Refentry extends DocBookRoot("refentry")
    case Topic extends DocBookRoot("topic")

    def bucket: XmlRoot = this match
      case Article | Book | Chapter | Appendix | Part | Set | Preface | Refentry | Topic =>
        XmlRoot.DocBook

  def of(localName: String): Option[XmlRoot] =
    TeiFileRoot.values.find(_.localName == localName).map(_.bucket)
      .orElse(EntityKind.forElement(localName).map(XmlRoot.Entity(_)))
      .orElse(DocBookRoot.values.find(_.localName == localName).map(_.bucket))

  def teiLocalNames: Set[String] =
    TeiFileRoot.values.map(_.localName).toSet

  def docBookLocalNames: Set[String] =
    DocBookRoot.values.map(_.localName).toSet
