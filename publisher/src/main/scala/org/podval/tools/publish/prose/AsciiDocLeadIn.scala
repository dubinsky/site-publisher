package org.podval.tools.publish.prose

/** AsciiDoc block openers that must not land at the beginning of a line. */
object AsciiDocLeadIn:
  private[prose] val directiveNames: List[String] =
    List("include", "ifdef", "ifndef", "ifeval", "endif")

  private val prefix: List[scala.util.matching.Regex] = List(
    """^(?://|====|----|\.\.\.\.|____|\*\*\*\*|\+\+\+\+|////|--|\|===|```)""".r,
    """^(?:'''|<<<|---|\*\*\*|___)""".r,
    """^\[.*\]$""".r,
    """^:[^:\s]+:""".r,
    s"^(?:${directiveNames.mkString("|")})::".r,
    """^//""".r,
    """^(?:NOTE|TIP|IMPORTANT|CAUTION|WARNING):[ \t]""".r,
    """^\.(?![ \t])""".r,
    """^(?:\*+|-+|\.{1,5}|\d{1,9}\.)[ \t]""".r,
    """^<\d+>[ \t]""".r,
    """^={1,6}[ \t]""".r,
    """^#{1,6}[ \t]""".r
  )

  def matches(remainder: String): Boolean =
    prefix.exists(_.findPrefixMatchOf(remainder).isDefined) || isDescriptionTerm(remainder)

  private[prose] def isDescriptionTerm(remainder: String): Boolean =
    val line: String = remainder.takeWhile(_ != '\n')
    val marker: Int = line.indexOf("::")
    if marker <= 0 then false
    else
      val term: String = line.substring(0, marker)
      val after: String = line.substring(marker + 2)
      val boundary: Boolean = after.headOption.exists(ch => ch == ' ' || ch == '\t')
      boundary && !term.head.isWhitespace && !term.contains(':') && !sentenceBoundary(term)

  private def sentenceBoundary(term: String): Boolean =
    def walk(rest: List[ProseLayout.Token]): Boolean = rest match
      case Nil => false
      case head :: tail =>
        val ended: Boolean = head match
          case word: ProseLayout.Token.Word =>
            ProseLayout.endsSentence(ProseLayout.visible(word), ProseLayout.nextWord(tail))
          case _ => false
        ended || walk(tail)
    walk(AsciiDocScanner.tokens(term))
