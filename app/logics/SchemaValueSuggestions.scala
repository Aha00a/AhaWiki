package logics

import logics.wikis.interpreters.InterpreterSchema
import models.tables.CalculatedSchemaOrg

/**
 * What the editor offers after a `#!Schema` property's tab, since 2026-12-21 (the owner's choice):
 * the values that property already has on this wiki, the most used first. Until then the editor
 * completed a block's class and its properties' names, and every value was typed out in full --
 * `genre Drama`, `countryOfOrigin KR`, a director's name as another page spells it.
 *
 * Only values on pages the reader may read: a value is a page's content. Each page counts once for
 * a value, whatever classes it declares (the table holds a row per class). Some properties hold a
 * value of their own on nearly every page, which nothing would repeat, and those offer nothing:
 * dates (InterpreterSchema.isDateKey), names, descriptions, addresses and pictures.
 */
object SchemaValueSuggestions {

  /** Properties whose values are each page's own. */
  val ownValueProperties: Set[String] = Set("name", "alternateName", "description", "url", "image", "sameAs", "identifier")

  /** A value longer than this is a sentence, not one to choose from a list. */
  val maxLength = 80

  val limit = 300

  def of(property: String, rows: Seq[CalculatedSchemaOrg], readable: String => Boolean): Seq[String] =
    if (property.isEmpty || ownValueProperties.contains(property) || InterpreterSchema.isDateKey(property)) Seq.empty
    else rows
      .filter(r => r.prop == property && r.value.trim.nonEmpty && r.value.length <= maxLength && readable(r.page))
      .map(r => (r.page, r.value.trim))
      .distinct
      .groupBy(_._2)
      .toSeq
      .map { case (value, pages) => (-pages.size, value) }
      .sorted
      .take(limit)
      .map(_._2)
}
