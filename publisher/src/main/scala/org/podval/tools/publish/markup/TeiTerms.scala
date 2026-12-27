package org.podval.tools.publish.markup

import org.podval.metadata.{Language, Name, PluralCategory}
import java.util.Locale

/** Localized labels for common TEI `@reason`, `@cert`, and `@unit` values, falling back to the raw value. */
object TeiTerms:
  private val reasonKeys: Set[String] = Set(
    "illegible", "lost", "damage", "omitted", "unclear",
    "faded", "cancelled", "deleted", "editorial", "sampling",
    "implied", "torn"
  )

  private val certKeys: Set[String] = Set(
    "high", "medium", "low", "unknown"
  )

  private val unitAliases: Map[String, String] = Map(
    "char" -> "tei.unit.char",
    "chars" -> "tei.unit.char",
    "character" -> "tei.unit.char",
    "characters" -> "tei.unit.char",
    "word" -> "tei.unit.word",
    "words" -> "tei.unit.word",
    "line" -> "tei.unit.line",
    "lines" -> "tei.unit.line",
    "page" -> "tei.unit.page",
    "pages" -> "tei.unit.page"
  )

  def reason(raw: String)(using Language.Spec): String =
    val key: String = raw.trim.toLowerCase(Locale.ROOT)
    if reasonKeys.contains(key) then Messages.text(s"tei.reason.$key")
    else raw

  def cert(raw: String)(using Language.Spec): String =
    val key: String = raw.trim.toLowerCase(Locale.ROOT)
    if certKeys.contains(key) then Messages.text(s"tei.cert.$key")
    else raw

  def extent(quantity: String, unit: Option[String])(using spec: Language.Spec): String =
    val qtyTrimmed: String = quantity.trim
    unit.map(_.trim).filter(_.nonEmpty) match
      case None => qtyTrimmed
      case Some(rawUnit) =>
        unitAliases.get(rawUnit.toLowerCase(Locale.ROOT)) match
          case None => s"$qtyTrimmed $rawUnit"
          case Some(termId) =>
            val found: Name = Messages.messages(termId).doFind(spec)
            val label: String = qtyTrimmed.toIntOption match
              case Some(n) =>
                val category: PluralCategory =
                  spec.language.fold(PluralCategory.Other)(_.pluralCategory(n))
                found.form(category)
                  .orElse(if n == 1 then Some(found.name) else found.plural)
                  .getOrElse(found.name)
              case None =>
                found.plural.getOrElse(found.name)
            s"$qtyTrimmed $label"
