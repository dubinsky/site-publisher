package org.podval.tools.publish.markup

import scala.annotation.tailrec
import java.util.Locale

/** Page-level Obsidian search: words, phrases, `OR`, exclusion, and `file` / `path` / `tag` / `task`.
  * `line:`, `section:`, `block:`, properties, and regular expressions stay ordinary words.
  */
object SearchQuery:
  enum Field derives CanEqual:
    case File, Path, Tag, Task, TaskTodo, TaskDone

  enum Node derives CanEqual:
    case Any
    case Word(text: String)
    case Phrase(tokens: Seq[String], raw: String)
    case Substr(text: String)
    case Not(node: Node)
    case And(nodes: Seq[Node])
    case Or(nodes: Seq[Node])
    case In(field: Field, node: Node)

  final case class TaskText(tokens: Seq[String], done: Boolean)

  /** `tags` are the authored strings. Matching strips `#` and ignores case. */
  final case class Hit(
    tokens: Seq[String],
    tags: Seq[String],
    fileName: String,
    sourcePath: String,
    tasks: Seq[TaskText]
  )

  final case class Parsed(node: Node, words: Seq[String])

  /** Match keys: letters, digits, and combining marks stay one word, then marks are stripped. */
  def tokens(text: String): Seq[String] =
    text.toLowerCase(Locale.ROOT)
      .split("[^\\p{L}\\p{N}\\p{M}]+")
      .toSeq
      .map(matchKey)
      .filter(_.nonEmpty)

  /** Lowercased text with combining marks removed. Highlighting keeps the original string. */
  def matchKey(text: String): String =
    text.toLowerCase(Locale.ROOT).replaceAll("\\p{M}+", "")

  def parse(text: String): Either[String, Parsed] =
    if text.trim.isEmpty then Left("empty query")
    else Parser.parse(text).map(node => Parsed(node, wordsOf(node)))

  def matches(node: Node, hit: Hit): Boolean =
    eval(node, hit, Mode.Text(hit.tokens))

  def wordsOf(node: Node): Seq[String] =
    def loop(current: Node, skipped: Boolean): Seq[String] = current match
      case Node.Not(inner) => loop(inner, skipped = true)
      case Node.In(field, _) if field == Field.File || field == Field.Path => Nil
      case Node.In(_, inner) => loop(inner, skipped)
      case Node.And(nodes) => nodes.flatMap(loop(_, skipped))
      case Node.Or(nodes) => nodes.flatMap(loop(_, skipped))
      case Node.Word(text) if !skipped && text.nonEmpty => Seq(text)
      case Node.Phrase(parts, _) if !skipped => parts
      case _ => Nil
    loop(node, skipped = false)

  private enum Mode:
    case Text(tokens: Seq[String])
    case Substring(haystack: String)
    case Tags(tags: Seq[String])

  private def eval(node: Node, hit: Hit, mode: Mode): Boolean = node match
    case Node.Any => true
    case Node.Not(inner) => !eval(inner, hit, mode)
    case Node.And(nodes) => nodes.forall(eval(_, hit, mode))
    case Node.Or(nodes) => nodes.exists(eval(_, hit, mode))
    case Node.Word(text) => wordHit(text, mode)
    case Node.Phrase(parts, raw) => phraseHit(parts, raw, mode)
    case Node.Substr(text) => substrHit(text, mode)
    case Node.In(field, inner) => inHit(field, inner, hit)

  private def wordHit(text: String, mode: Mode): Boolean = mode match
    case Mode.Text(tokens) => text.nonEmpty && tokens.contains(text)
    case Mode.Substring(haystack) => haystack.contains(matchKey(text))
    case Mode.Tags(tags) => tagHit(tags, text)

  private def phraseHit(parts: Seq[String], raw: String, mode: Mode): Boolean = mode match
    case Mode.Text(tokens) => parts.nonEmpty && contiguous(tokens, parts)
    case Mode.Substring(haystack) => haystack.contains(matchKey(raw))
    case Mode.Tags(tags) => tagHit(tags, raw)

  private def substrHit(text: String, mode: Mode): Boolean =
    val needle: String = matchKey(text)
    mode match
      case Mode.Substring(haystack) => needle.nonEmpty && haystack.contains(needle)
      case Mode.Tags(tags) => tagHit(tags, text)
      case Mode.Text(tokens) => needle.nonEmpty && tokens.contains(needle)

  private def inHit(field: Field, inner: Node, hit: Hit): Boolean = field match
    case Field.File =>
      eval(inner, hit, Mode.Substring(matchKey(hit.fileName)))
    case Field.Path =>
      eval(inner, hit, Mode.Substring(matchKey(hit.sourcePath)))
    case Field.Tag =>
      eval(inner, hit, Mode.Tags(hit.tags.map(normalizeTag)))
    case Field.Task =>
      hit.tasks.exists(task => eval(inner, hit, Mode.Text(task.tokens)))
    case Field.TaskTodo =>
      hit.tasks.exists(task => !task.done && eval(inner, hit, Mode.Text(task.tokens)))
    case Field.TaskDone =>
      hit.tasks.exists(task => task.done && eval(inner, hit, Mode.Text(task.tokens)))

  private def tagHit(tags: Seq[String], query: String): Boolean =
    val wanted: String = normalizeTag(query)
    wanted.nonEmpty && tags.exists(tag => tag == wanted || tag.startsWith(s"$wanted/"))

  private def normalizeTag(tag: String): String =
    val trimmed: String = matchKey(tag.trim)
    if trimmed.startsWith("#") then trimmed.substring(1) else trimmed

  private def contiguous(haystack: Seq[String], needle: Seq[String]): Boolean =
    haystack.sliding(needle.length).contains(needle)

  private object Parser:
    def parse(text: String): Either[String, Node] =
      parseOr(text).flatMap: (node, rest) =>
        val left: String = skip(rest)
        if left.startsWith(")") then Left("extra parenthesis")
        else if left.nonEmpty then Left("unparsed query")
        else Right(node)

    private def parseOr(text: String): Either[String, (Node, String)] =
      parseAnd(text).flatMap: (first, rest) =>
        @tailrec
        def loop(acc: List[Node], left: String): Either[String, (Node, String)] =
          val skipped: String = skip(left)
          if !peekOr(skipped) then Right((orNode(first +: acc.reverse), skipped))
          else parseAnd(dropOr(skipped)) match
            case Left(error) => Left(error)
            case Right((next, after)) => loop(next :: acc, after)
        loop(Nil, rest)

    private def parseAnd(text: String): Either[String, (Node, String)] =
      @tailrec
      def loop(acc: List[Node], left: String): Either[String, (Node, String)] =
        val skipped: String = skip(left)
        if skipped.isEmpty || skipped.startsWith(")") || peekOr(skipped) then
          if acc.isEmpty then Left("missing search term")
          else Right((andNode(acc.reverse), skipped))
        else parseAtom(skipped) match
          case Left(error) => Left(error)
          case Right((node, after)) => loop(node :: acc, after)
      loop(Nil, text)

    private def parseAtom(text: String): Either[String, (Node, String)] =
      val skipped: String = skip(text)
      if skipped.startsWith("(") then parseGroup(skipped.substring(1))
      else if skipped.startsWith("\"") then
        parseQuoted(skipped.substring(1)).map: (raw, rest) =>
          (phraseNode(raw), rest)
      else if skipped.startsWith("-") && boundaryAfterDash(skipped) then
        parseAtom(skipped.substring(1)).map: (node, rest) =>
          (Node.Not(node), rest)
      else
        val (lexeme, rest) = readLexeme(skipped)
        val negated: Boolean = lexeme.startsWith("-") && lexeme.length > 1
        val body: String = if negated then lexeme.substring(1) else lexeme
        lexemeNode(body, rest).map: (node, after) =>
          (if negated then Node.Not(node) else node, after)

    private def parseGroup(text: String): Either[String, (Node, String)] =
      parseOr(text).flatMap: (node, rest) =>
        val skipped: String = skip(rest)
        if skipped.startsWith(")") then Right((node, skipped.substring(1)))
        else Left("unclosed parenthesis")

    private def lexemeNode(body: String, rest: String): Either[String, (Node, String)] =
      operatorSplit(body) match
        case None => Right((bare(body), rest))
        case Some((field, inline)) =>
          if inline.nonEmpty then Right((Node.In(field, inlineNode(field, inline)), rest))
          else
            val skipped: String = skip(rest)
            if skipped.startsWith("(") then
              parseGroup(skipped.substring(1)).map: (node, after) =>
                (Node.In(field, node), after)
            else if skipped.startsWith("\"") then
              parseQuoted(skipped.substring(1)).map: (raw, after) =>
                (Node.In(field, quotedArgument(field, raw)), after)
            else Right((Node.In(field, Node.Any), rest))

    private def operatorSplit(body: String): Option[(Field, String)] =
      val colon: Int = body.indexOf(':')
      if colon <= 0 then None
      else fieldOf(body.substring(0, colon)).map(field => (field, body.substring(colon + 1)))

    private def fieldOf(name: String): Option[Field] = name.toLowerCase(Locale.ROOT) match
      case "file" => Some(Field.File)
      case "path" => Some(Field.Path)
      case "tag" => Some(Field.Tag)
      case "task" => Some(Field.Task)
      case "task-todo" => Some(Field.TaskTodo)
      case "task-done" => Some(Field.TaskDone)
      case _ => None

    private def inlineNode(field: Field, raw: String): Node = field match
      case Field.File | Field.Path => Node.Substr(raw)
      case Field.Tag => Node.Word(raw)
      case Field.Task | Field.TaskTodo | Field.TaskDone => wordsNode(raw)

    private def quotedArgument(field: Field, raw: String): Node = field match
      case Field.File | Field.Path | Field.Tag => Node.Substr(raw)
      case Field.Task | Field.TaskTodo | Field.TaskDone => phraseNode(raw)

    private def phraseNode(raw: String): Node =
      tokens(raw) match
        case Nil => Node.Word("")
        case parts => Node.Phrase(parts, raw)

    private def wordsNode(raw: String): Node = bare(raw)

    private def bare(body: String): Node =
      tokens(body) match
        case Nil => Node.Word("")
        case Seq(one) => Node.Word(one)
        case many => Node.And(many.map(Node.Word(_)))

    private def andNode(nodes: Seq[Node]): Node = nodes match
      case Seq(one) => one
      case many => Node.And(many)

    private def orNode(nodes: Seq[Node]): Node = nodes match
      case Seq(one) => one
      case many => Node.Or(many)

    private def boundaryAfterDash(text: String): Boolean =
      text.length == 1 || {
        val next: Char = text.charAt(1)
        next.isWhitespace || next == '(' || next == ')' || next == '"'
      }

    private def peekOr(text: String): Boolean =
      val (lexeme, _) = readLexeme(skip(text))
      lexeme == "OR"

    private def dropOr(text: String): String =
      val (_, rest) = readLexeme(skip(text))
      rest

    private def readLexeme(text: String): (String, String) =
      text.span(c => !c.isWhitespace && c != '(' && c != ')' && c != '"')

    private def skip(text: String): String = text.dropWhile(_.isWhitespace)

    private def parseQuoted(text: String): Either[String, (String, String)] =
      val acc: StringBuilder = StringBuilder()
      @tailrec
      def loop(rest: String): Either[String, (String, String)] =
        if rest.isEmpty then Left("unclosed quote")
        else if rest.startsWith("\\\"") then
          acc.append('"')
          loop(rest.substring(2))
        else if rest.startsWith("\"") then Right((acc.toString, rest.substring(1)))
        else
          acc.append(rest.head)
          loop(rest.substring(1))
      loop(text)
