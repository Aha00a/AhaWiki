package com.aha00a.logics

import logics.SchemaPropertySuggestions
import models.tables.CalculatedSchemaOrg.ClsPropCnt
import org.scalatest.freespec.AnyFreeSpec

/** What the editor offers at the start of a line in a #!Schema block: SchemaPropertySuggestions. */
class SchemaPropertySuggestionsSpec extends AnyFreeSpec {

  private def offered(classes: String*)(used: ClsPropCnt*): Seq[String] = SchemaPropertySuggestions.of(classes, used)

  "what the class's own pages have comes first, the most written first, then by name" in {
    val names = offered("Movie")(ClsPropCnt("Movie", "genre", 2), ClsPropCnt("Movie", "director", 5), ClsPropCnt("Movie", "actor", 2), ClsPropCnt("Movie", "Cinematography", 1))
    // A label the vocabulary does not have is offered where a page of the class has it, as before.
    assert(names.take(4) === Seq("director", "actor", "genre", "Cinematography"))
  }

  "then what the vocabulary gives it: its own by name, then those of the classes over it, the nearest first" in {
    val names = offered("Movie")()
    assert(names.take(3) === Seq("actor", "actors", "countryOfOrigin"))
    // Movie's, CreativeWork's and Thing's.
    assert(names.indexOf("director") < names.indexOf("about"))
    assert(names.indexOf("about") < names.indexOf("additionalType"))
    assert(names.contains("name"))
    assert(names.distinct === names)
    assert(!names.contains("servesCuisine"))
  }

  // schema.org gives Restaurant nothing of its own. Until 2026-12-26 its first page was offered nothing.
  "a class with no property of its own is offered those of the classes over it, whichever way up they are" in {
    val names = offered("Restaurant")()
    // FoodEstablishment's, LocalBusiness's, and both Place's and Organization's.
    Seq("servesCuisine", "openingHours", "geo", "founder", "name").foreach(name => assert(names.contains(name), name))
    assert(names.indexOf("servesCuisine") < names.indexOf("openingHours"))
    assert(names.indexOf("openingHours") < names.indexOf("geo"))
  }

  "before the vocabulary comes what the nearest classes' pages have" - {
    val restaurants = Seq(ClsPropCnt("Restaurant", "address", 9), ClsPropCnt("Restaurant", "servesCuisine", 5))
    val people = Seq(ClsPropCnt("Person", "birthDate", 50), ClsPropCnt("Person", "address", 1))

    "under the class right over it" in {
      assert(offered("Distillery")(restaurants ++ people: _*).take(2) === Seq("address", "servesCuisine"))
    }

    "but only what the class may have itself" in {
      // Place is over both, and a park serves no food.
      val names = offered("Park")(restaurants ++ people: _*)
      assert(names.head === "address")
      assert(!names.contains("servesCuisine"))
      assert(!names.contains("birthDate"))
    }

    "under itself before under those over it" in {
      val used = restaurants ++ Seq(ClsPropCnt("Corporation", "tickerSymbol", 1), ClsPropCnt("Movie", "name", 99))
      assert(offered("Place")(used: _*).head === "address")
      assert(offered("Organization")(used: _*).take(1) === Seq("address"))
      // No page is under Volcano or right over it, and the next up is Place.
      assert(offered("Volcano")(used: _*).head === "address")
    }

    "from further up when no page is nearer" in {
      assert(offered("Person")(ClsPropCnt("Movie", "name", 9), ClsPropCnt("Movie", "director", 9)).head === "name")
    }
  }

  // As 27 pages of aha00a.com are written: `#!Schema SoftwareApplication SoftwareSourceCode`.
  "a block of several classes is offered what each has and may have" in {
    val names = offered("SoftwareApplication", "SoftwareSourceCode")(
      ClsPropCnt("SoftwareApplication", "operatingSystem", 2), ClsPropCnt("SoftwareApplication", "license", 2), ClsPropCnt("SoftwareSourceCode", "license", 1))
    assert(names.take(2) === Seq("license", "operatingSystem"))
    Seq("codeRepository", "softwareVersion", "author", "name").foreach(name => assert(names.contains(name), name))
    assert(names.distinct === names)
  }

  "a name that is no class is offered what its pages have" in {
    assert(offered("QMovie")(ClsPropCnt("QMovie", "genre", 1), ClsPropCnt("Movie", "director", 1)) === Seq("genre"))
    assert(offered("QMovie")() === Seq())
  }

  "of the vocabulary alone" in {
    assert(SchemaPropertySuggestions.ofVocabulary(Seq("Thing")).contains("name"))
    assert(SchemaPropertySuggestions.ofVocabulary(Seq("ComputerLanguage")).head === "designer")
  }
}
