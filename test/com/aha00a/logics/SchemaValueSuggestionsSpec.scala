package com.aha00a.logics

import logics.SchemaValueSuggestions
import models.tables.CalculatedSchemaOrg
import org.scalatest.freespec.AnyFreeSpec

/** What the editor offers after a #!Schema property's tab: SchemaValueSuggestions. */
class SchemaValueSuggestionsSpec extends AnyFreeSpec {
  private def row(page: String, prop: String, value: String, cls: String = "Movie") = CalculatedSchemaOrg(page, cls, prop, value)
  private val everyone: String => Boolean = _ => true

  "the most used first, then by the value itself" in {
    val rows = Seq(row("A", "genre", "Drama"), row("B", "genre", "Drama"), row("C", "genre", "Thriller"), row("D", "genre", "Comedy"))
    assert(SchemaValueSuggestions.of("genre", rows, everyone) === Seq("Drama", "Comedy", "Thriller"))
  }

  "a page counts once for a value, whatever classes it declares" in {
    val rows = Seq(row("A", "genre", "Drama", "Movie"), row("A", "genre", "Drama", "CreativeWork"), row("B", "genre", "Thriller"), row("C", "genre", "Thriller"))
    assert(SchemaValueSuggestions.of("genre", rows, everyone) === Seq("Thriller", "Drama"))
  }

  "only values on pages the reader may read" in {
    val rows = Seq(row("Open", "genre", "Drama"), row("Hidden", "genre", "Secret Genre"))
    assert(SchemaValueSuggestions.of("genre", rows, _ == "Open") === Seq("Drama"))
  }

  "only the property asked for, and no empty or sentence-long value" in {
    val rows = Seq(row("A", "genre", "Drama"), row("A", "countryOfOrigin", "KR"), row("B", "genre", " "), row("C", "genre", "x" * 81))
    assert(SchemaValueSuggestions.of("genre", rows, everyone) === Seq("Drama"))
  }

  "nothing for a property whose values are each page's own: dates, names, descriptions, addresses" in {
    for (property <- Seq("datePublished", "birthDate", "name", "description", "url", "image", "sameAs"))
      assert(SchemaValueSuggestions.of(property, Seq(row("A", property, "x"), row("B", property, "x")), everyone) === Seq.empty, property)
    assert(SchemaValueSuggestions.of("", Seq(row("A", "", "x")), everyone) === Seq.empty)
  }
}
