package com.aha00a.logics

import logics.CalculatedSchemaOrg.classAndBelow
import logics.DefaultPageLogic
import logics.DefaultPageLogic.SchemaFacet
import models.tables.CalculatedSchemaOrg
import org.scalatest.freespec.AnyFreeSpec

/**
 * `schema:TVSeries:publisher`, `schema:publisher:JTBC` and `schema:TVSeries:publisher:JTBC`: which
 * names exist, and what their pages say given the rows. Reading the rows needs a database and is not covered here.
 */
class SchemaFacetPageSpec extends AnyFreeSpec {
  private def row(page: String, value: String): CalculatedSchemaOrg =
    CalculatedSchemaOrg(page, "TVSeries", "publisher", value)

  private val rows = Seq(row("A", "KBS"), row("B", "JTBC"), row("C", "JTBC"))

  private def content(value: Option[String], of: Seq[CalculatedSchemaOrg] = rows): String =
    DefaultPageLogic.schemaFacetPageContent(SchemaFacet(Some("TVSeries"), "publisher", value), of)

  private def everyClass(value: String, of: Seq[CalculatedSchemaOrg]): String =
    DefaultPageLogic.schemaFacetPageContent(SchemaFacet(None, "publisher", Some(value)), of)

  "which names exist" - {
    "a class and a property, with or without a value" in {
      assert(DefaultPageLogic.parseSchemaFacet("schema:TVSeries:publisher") === Some(SchemaFacet(Some("TVSeries"), "publisher", None)))
      assert(DefaultPageLogic.parseSchemaFacet("schema:TVSeries:publisher:JTBC") === Some(SchemaFacet(Some("TVSeries"), "publisher", Some("JTBC"))))
      assert(DefaultPageLogic.isDefined("schema:TVSeries:publisher"))
      assert(DefaultPageLogic.isDefined("schema:TVSeries:publisher:JTBC"))
    }

    "a property and a value, in every class" in {
      assert(DefaultPageLogic.parseSchemaFacet("schema:publisher:JTBC") === Some(SchemaFacet(None, "publisher", Some("JTBC"))))
      assert(DefaultPageLogic.isDefined("schema:publisher:JTBC"))
    }

    "a value may itself hold a colon" in {
      assert(DefaultPageLogic.parseSchemaFacet("schema:TVSeries:url:https://example.com") === Some(SchemaFacet(Some("TVSeries"), "url", Some("https://example.com"))))
      assert(DefaultPageLogic.parseSchemaFacet("schema:url:https://example.com") === Some(SchemaFacet(None, "url", Some("https://example.com"))))
    }

    "another property's name after a value begins another condition" in {
      assert(DefaultPageLogic.parseSchemaFacet("schema:genre:무협:countryOfOrigin:KR") ===
        Some(SchemaFacet(None, "genre", Some("무협"), Seq("countryOfOrigin" -> "KR"))))
      assert(DefaultPageLogic.parseSchemaFacet("schema:BookSeries:genre:무협:genre:Munchkin:countryOfOrigin:KR") ===
        Some(SchemaFacet(Some("BookSeries"), "genre", Some("무협"), Seq("genre" -> "Munchkin", "countryOfOrigin" -> "KR"))))
      assert(DefaultPageLogic.parseSchemaFacet("schema:isPartOf:Avengers: Doomsday:countryOfOrigin:US") ===
        Some(SchemaFacet(None, "isPartOf", Some("Avengers: Doomsday"), Seq("countryOfOrigin" -> "US"))))
      assert(DefaultPageLogic.parseSchemaFacet("schema:genre:Drama:url:https://example.com") ===
        Some(SchemaFacet(None, "genre", Some("Drama"), Seq("url" -> "https://example.com"))))
    }

    "a colon and any other word is still the value's" in {
      Seq("Avengers: Doomsday", "Daredevil: Born Again: Season One", "a:notAProperty:b", "a:Movie:b", "KR:genre", "KR:genre:", "genre:무협").foreach { value =>
        assert(DefaultPageLogic.parseSchemaFacet(s"schema:Movie:name:$value") === Some(SchemaFacet(Some("Movie"), "name", Some(value))), value)
      }
    }

    "conditions in another order have one name between them" in {
      val name = "schema:BookSeries:countryOfOrigin:KR:genre:무협"
      assert(DefaultPageLogic.canonicalName("schema:BookSeries:genre:무협:countryOfOrigin:KR") === name)
      assert(DefaultPageLogic.canonicalName(name) === name)
      Seq("schema:publisher:JTBC", "schema:TVSeries:publisher", "schema:TVSeries", "FrontPage", "a:genre:b:name:c").foreach(other => assert(DefaultPageLogic.canonicalName(other) === other))
    }

    // `:actor:a` 254 times fits an address, and until 2026-12-26 read every actor of the wiki as often.
    "a name holds eight conditions at most, each of them once" in {
      def named(conditions: Seq[(String, String)]) = "schema:Movie:" + conditions.map { case (prop, value) => s"$prop:$value" }.mkString(":")
      val eight = (1 to 8).map(i => "actor" -> s"a$i")

      assert(DefaultPageLogic.parseSchemaFacet(named(eight)).map(_.having) === Some(eight))
      assert(DefaultPageLogic.parseSchemaFacet(named(eight :+ ("genre" -> "Drama"))) === None)
      assert(!DefaultPageLogic.isDefined(named(eight :+ ("genre" -> "Drama"))))

      val again = named(Seq.fill(254)("actor" -> "a"))
      assert(DefaultPageLogic.parseSchemaFacet(again) === Some(SchemaFacet(Some("Movie"), "actor", Some("a"))))
      assert(DefaultPageLogic.canonicalName(again) === "schema:Movie:actor:a")
      assert(DefaultPageLogic.parseSchemaFacet(named(Seq("actor" -> "a", "genre" -> "Drama", "actor" -> "a", "genre" -> "Drama"))).map(_.having) ===
        Some(Seq("actor" -> "a", "genre" -> "Drama")))
    }

    "an empty value is the page without one" in {
      assert(DefaultPageLogic.parseSchemaFacet("schema:TVSeries:publisher:") === Some(SchemaFacet(Some("TVSeries"), "publisher", None)))
    }

    "a term the vocabulary does not have is not a page" in {
      assert(!DefaultPageLogic.isDefined("schema:TVSeries:KR"))
      assert(!DefaultPageLogic.isDefined("schema:NoSuchClass:publisher:JTBC"))
    }

    "after a class the next term must be a property" in {
      assert(!DefaultPageLogic.isDefined("schema:TVSeries:Movie"))
      assert(!DefaultPageLogic.isDefined("schema:TVSeries:Movie:JTBC"))
    }

    "after a property the next term is a value, whatever it looks like" in {
      assert(DefaultPageLogic.parseSchemaFacet("schema:publisher:TVSeries") === Some(SchemaFacet(None, "publisher", Some("TVSeries"))))
    }

    "a value cannot span lines" in {
      assert(!DefaultPageLogic.isDefined("schema:TVSeries:publisher:a\n= b"))
    }

    "a property this wiki defines is a page, as schema.org's are, and a label from an infobox is not" in {
      // public/schema.org/custom.jsonld; aha00a.com's programming languages have it.
      assert(DefaultPageLogic.isDefined("schema:designer"))
      assert(DefaultPageLogic.isDefined("schema:ComputerLanguage:designer"))
      assert(DefaultPageLogic.isDefined("schema:designer:Dennis Ritchie"))
      // As aha00a.com's Microsoft wrote them: no property's name, and no page.
      assert(!DefaultPageLogic.isDefined("schema:Services"))
      assert(!DefaultPageLogic.isDefined("schema:Company type"))
    }

    "the single-term pages are not affected" in {
      assert(DefaultPageLogic.isDefined("schema:TVSeries"))
      assert(DefaultPageLogic.isDefined("schema:publisher"))
      assert(DefaultPageLogic.isDefined("schema:Schema"))
    }
  }

  // A class nobody rates: its pages are listed by name. (A restaurant is rated by its guests, not by this wiki.)
  private def cuisine(page: String, value: String): CalculatedSchemaOrg = CalculatedSchemaOrg(page, "Restaurant", "servesCuisine", value)
  private val restaurants = Seq(cuisine("A", "Thai"), cuisine("B", "Korean"), cuisine("C", "Korean"))
  private def named(value: String, of: Seq[CalculatedSchemaOrg] = restaurants): String =
    DefaultPageLogic.schemaFacetPageContent(SchemaFacet(Some("Restaurant"), "servesCuisine", Some(value)), of)

  "a value's page" - {
    "lists the pages holding that value and no others" in {
      val page = named("Korean")

      assert(page.contains(""" 1. ["B"]"""))
      assert(page.contains(""" 1. ["C"]"""))
      assert(!page.contains(""" 1. ["A"]"""))
      assert(!page.contains("#!Query"))
    }

    "lists a page once when two rows hold the same value" in {
      val page = named("Korean", Seq(cuisine("B", "Korean"), cuisine("B", "Korean")))

      assert(page.split("""\["B"\]""", -1).length === 2)
    }

    // Films, series and books are what this wiki rates. Their pages are a table that says so, drawn
    // by the query a reader would have written for it, and not three columns of names.
    "of a class that is rated is a table: its rating first and highest first, then when and by whom" in {
      val page = content(Some("JTBC"))

      assert(page.contains("[[[#!Query TVSeries\nwhere\tpublisher\t=\tJTBC\nshow\tratingValue\tstartDate\tauthor\nsort\tratingValue\tdesc\nlimit\t500\n]]]"))
      assert(!page.contains(""" 1. ["B"]"""))
      assert(page.contains("""["schema:TVSeries:publisher" All values]"""))
    }

    "has a table for each of the rated classes, with the date and the maker that class has" in {
      def shown(cls: String) = DefaultPageLogic.schemaFacetPageContent(SchemaFacet(Some(cls), "inLanguage", Some("ko")), Seq(CalculatedSchemaOrg("A", cls, "inLanguage", "ko")))
        .linesIterator.find(_.startsWith("show\t")).map(_.split("\t").toSeq.tail)

      assert(shown("Movie") === Some(Seq("ratingValue", "datePublished", "director")))
      assert(shown("TVSeries") === Some(Seq("ratingValue", "startDate", "author")))
      assert(shown("Book") === Some(Seq("ratingValue", "datePublished", "author")))
      assert(shown("BookSeries") === Some(Seq("ratingValue", "startDate", "author")))
      assert(shown("ComicSeries") === Some(Seq("ratingValue", "startDate", "author")))
      assert(shown("Article") === None)
    }

    "leaves out the column every row would say the same in" in {
      val page = DefaultPageLogic.schemaFacetPageContent(SchemaFacet(Some("Movie"), "director", Some("BONG Joon-ho")), Seq(CalculatedSchemaOrg("A", "Movie", "director", "BONG Joon-ho")))

      assert(page.contains("where\tdirector\t=\tBONG Joon-ho\nshow\tratingValue\tdatePublished\nsort"))
    }

    // The value is in a block's text there. One that would end the block, or that a query reads
    // as something else, is not put there: its pages are listed by name, as before.
    "lists by name a value that a query's text cannot hold" in {
      Seq("a]]]b", "[[[a", "a `b` c", "today").foreach { value =>
        val page = content(Some(value), Seq(row("B", value)))

        assert(!page.contains("#!Query"), value)
        assert(page.contains(""" 1. ["B"]"""), value)
      }
    }

    "links back to every value" in {
      assert(content(Some("JTBC")).contains("""["schema:TVSeries:publisher" All values]"""))
    }

    "with no match lists the values in use instead of being empty" in {
      val page = content(Some("대한민국"))

      assert(page.contains("No page has this value."))
      // The same list the property's page has, counts and all.
      assert(page.contains(""" 1. ["schema:TVSeries:publisher:JTBC" JTBC] (2)"""))
      assert(page.contains(""" 1. ["schema:TVSeries:publisher:KBS" KBS] (1)"""))
    }

    "with no rows at all says so" in {
      assert(content(Some("JTBC"), Seq()).contains("No page has this property."))
    }

    "never turns the value from the URL into markup" in {
      val page = content(Some("[[Html(<b>x</b>)]]"))

      assert(!page.contains("[[Html"))
      assert(page.linesIterator.next() === """= ["schema:TVSeries" TV Series] ["schema:publisher" Publisher] ((Html(<b>x</b>)))""")
    }
  }

  // Until 2026-12-18 the title was «TV Series: Publisher: JTBC» in plain words, and a line under it
  // linked the first two again.
  "a page's title" - {
    "is its names, each a link to its own page: the class, the property, the value" in {
      assert(content(Some("JTBC")).linesIterator.next() === """= ["schema:TVSeries" TV Series] ["schema:publisher" Publisher] ["JTBC" JTBC]""")
    }

    "is the class and the property on the page of a property in a class" in {
      assert(content(None).linesIterator.next() === """= ["schema:TVSeries" TV Series] ["schema:publisher" Publisher]""")
    }

    "is the property and the value on the page of a value in every class" in {
      assert(everyClass("JTBC", Seq(row("A", "JTBC"))).linesIterator.next() === """= ["schema:publisher" Publisher] ["JTBC" JTBC]""")
    }

    "has a value as text when no page wrote it" in {
      val names = """= ["schema:TVSeries" TV Series] ["schema:publisher" Publisher] """
      assert(content(Some("Nobody")).linesIterator.next() === names + "Nobody")
      assert(content(Some("a]b")).linesIterator.next() === names + "a)b")
    }

    "has a value that is an address as a link to it, or as text when a link cannot hold it" in {
      val names = """= ["schema:TVSeries" TV Series] ["schema:publisher" Publisher] """
      Seq("https://example.com/a|b" -> """["https://example.com/a|b" https://example.com/a|b]""", "https://example.com/a\"b" -> "https://example.com/a\"b", "https://example.com/[a" -> "https://example.com/(a").foreach { case (value, written) =>
        assert(content(Some(value), Seq(row("B", value))).linesIterator.next() === names + written, value)
      }
    }

    // A name with a nickname in it: a wiki of films has dozens. The quoted form of a link cannot
    // hold a quote, and the one with a bar can.
    "links a value that holds a quote, in the form of a link that can" in {
      val value = "Benjamin \"Ben\" Whittaker"
      val title = content(Some(value), Seq(row("B", value))).linesIterator.next()

      assert(title.endsWith(""" [Benjamin "Ben" Whittaker|Benjamin "Ben" Whittaker]"""))
    }

    "is not said again under it" in {
      Seq(content(Some("JTBC")), content(None), everyClass("JTBC", Seq(row("A", "JTBC")))).foreach { page =>
        assert(!page.contains(" / "))
        assert(page.split("""\["schema:publisher" Publisher\]""", -1).length === 2)
      }
      // The property's link in the title is where «All values» of every class would lead.
      assert(!everyClass("JTBC", Seq(row("A", "JTBC"))).contains("All values"))
    }
  }

  "several conditions" - {
    def of(page: String, cls: String, prop: String, value: String) = CalculatedSchemaOrg(page, cls, prop, value)
    val genre = Seq(of("Novel", "BookSeries", "genre", "무협"), of("Comic", "ComicSeries", "genre", "무협"), of("Chinese", "BookSeries", "genre", "무협"), of("Other", "BookSeries", "genre", "Drama"), of("Thing", "Article", "genre", "무협"))
    val country = Seq(of("Novel", "BookSeries", "countryOfOrigin", "KR"), of("Comic", "ComicSeries", "countryOfOrigin", "KR"), of("Chinese", "BookSeries", "countryOfOrigin", "CN"), of("Other", "BookSeries", "countryOfOrigin", "KR"), of("Thing", "Article", "countryOfOrigin", "KR"))
    def shown(name: String, rows: Seq[CalculatedSchemaOrg] = genre ++ country) = {
      val facet = DefaultPageLogic.parseSchemaFacet(name).get
      val declaring = rows.filter(row => classAndBelow(facet.cls.toSeq: _*).contains(row.cls)).map(row => row.page -> row.cls).toSet
      DefaultPageLogic.schemaConditionsPageContent(facet, facet.having.map { case (prop, value) => rows.filter(row => row.prop == prop && row.value == value) }, declaring)
    }

    "are a table of the class's pages that meet them all" in {
      val page = shown("schema:BookSeries:genre:무협:countryOfOrigin:KR")

      assert(page.linesIterator.next() === """= ["schema:BookSeries" Book Series] ["schema:genre" Genre] ["무협" 무협] ["schema:countryOfOrigin" Country Of Origin] ["KR" KR]""")
      assert(page.contains("[[[#!Query BookSeries\nwhere\tgenre\t=\t무협\nwhere\tcountryOfOrigin\t=\tKR\nshow\tratingValue\tstartDate\tauthor\nsort"))
      assert(!page.contains("== "))
    }

    "without a class have a heading for each class that has such a page, and names under one nobody rates" in {
      val page = shown("schema:genre:무협:countryOfOrigin:KR")

      assert(page.linesIterator.filter(_.startsWith("== ")).toSeq === Seq(
        """== ["schema:Article:countryOfOrigin:KR:genre:무협" Article]""",
        """== ["schema:BookSeries:countryOfOrigin:KR:genre:무협" Book Series]""",
        """== ["schema:ComicSeries:countryOfOrigin:KR:genre:무협" Comic Series]"""))
      assert(page.contains(""" 1. ["Thing"]"""))
      assert(page.contains("[[[#!Query ComicSeries\nwhere\tgenre\t=\t무협\nwhere\tcountryOfOrigin\t=\tKR\n"))
    }

    "that no page meets together say how many pages meet each" in {
      val page = shown("schema:BookSeries:genre:Drama:countryOfOrigin:CN")

      assert(page.contains("No page has all of these values."))
      assert(page.contains(""" * ["schema:BookSeries:genre:Drama" Genre Drama] (1)"""))
      assert(page.contains(""" * ["schema:BookSeries:countryOfOrigin:CN" Country Of Origin CN] (1)"""))
      assert(!page.contains("#!Query"))
    }

    "of a class that has others under it are listed under the heading of each" in {
      val page = shown("schema:CreativeWork:genre:무협:countryOfOrigin:KR")

      assert(page.linesIterator.filter(_.startsWith("== ")).toSeq === Seq(
        """== ["schema:Article:countryOfOrigin:KR:genre:무협" Article] (1) == #Article""",
        """== ["schema:BookSeries:countryOfOrigin:KR:genre:무협" Book Series] (1) == #BookSeries""",
        """== ["schema:ComicSeries:countryOfOrigin:KR:genre:무협" Comic Series] (1) == #ComicSeries"""))
      assert(page.contains("[[[#!Query BookSeries\nwhere\tgenre\t=\t무협\nwhere\tcountryOfOrigin\t=\tKR\n"))

      // Each condition's own page is that class's too: it lists what is under the class as well.
      val none = shown("schema:CreativeWork:genre:Drama:countryOfOrigin:CN")
      assert(none.contains(""" * ["schema:CreativeWork:genre:Drama" Genre Drama] (1)"""))
      assert(none.contains(""" * ["schema:CreativeWork:countryOfOrigin:CN" Country Of Origin CN] (1)"""))
    }

    // Until 2026-12-26 a page had to have them all in one block, and a rating is in a block of its own.
    "are met by a page whichever of its blocks says each" in {
      val rows = Seq(
        of("Film", "Movie", "countryOfOrigin", "KR"), of("Film", "Rating", "ratingValue", "9.0"),
        of("Unrated", "Movie", "countryOfOrigin", "KR"),
        of("Show", "TVSeries", "countryOfOrigin", "KR"), of("Show", "Rating", "ratingValue", "9.0"),
        of("Rated alone", "Rating", "ratingValue", "9.0"),
      )

      val films = shown("schema:Movie:countryOfOrigin:KR:ratingValue:9.0", rows)
      assert(films.contains("[[[#!Query Movie\nwhere\tcountryOfOrigin\t=\tKR\nwhere\tratingValue\t=\t9.0\nshow\tdatePublished\tdirector\nsort"))

      // Listed as what they are, and not a second time as ratings.
      assert(shown("schema:countryOfOrigin:KR:ratingValue:9.0", rows).linesIterator.filter(_.startsWith("== ")).toSeq === Seq(
        """== ["schema:Movie:countryOfOrigin:KR:ratingValue:9.0" Movie]""",
        """== ["schema:TVSeries:countryOfOrigin:KR:ratingValue:9.0" TV Series]"""))
      assert(shown("schema:Rating:countryOfOrigin:KR:ratingValue:9.0", rows).contains(""" 1. ["Film"]"""))

      // How many films have each. The page of the rating in the class Movie would list none: it is the Rating's.
      val none = shown("schema:Movie:countryOfOrigin:CN:ratingValue:9.0", rows)
      assert(none.contains(" * Country Of Origin CN (0)"))
      assert(none.contains(""" * ["schema:ratingValue:9.0" Rating Value 9.0] (1)"""))
    }

    "never turn a value from the address into markup" in {
      val page = shown("schema:BookSeries:genre:무협:countryOfOrigin:[[Html(<b>x</b>)]]")

      assert(!page.contains("[[Html"))
      assert(page.contains("(0)"))
    }
  }

  "a value in every class" - {
    val mixed = Seq(row("A", "JTBC"), CalculatedSchemaOrg("M", "Movie", "publisher", "JTBC"), row("B", "KBS"))

    "groups the pages by class, each heading narrowing to that class" in {
      val page = everyClass("JTBC", mixed)

      assert(page.contains("""== ["schema:Movie:publisher:JTBC" Movie]"""))
      assert(page.contains("""== ["schema:TVSeries:publisher:JTBC" TV Series]"""))
      assert(!page.contains(""" 1. ["B"]"""))
    }

    // Until 2026-12-18 every class here was three columns of names, and a reader went on to each
    // class's own page for its table.
    "lists a rated class under its heading as that class's own page does, and any other by name" in {
      val page = everyClass("JTBC", mixed :+ CalculatedSchemaOrg("N", "Article", "publisher", "JTBC"))
      def table(cls: String, columns: String) = s"[[[#!Query $cls\nwhere\tpublisher\t=\tJTBC\nshow\t$columns\nsort\tratingValue\tdesc\nlimit\t500\n]]]"

      assert(page.contains("== [\"schema:Movie:publisher:JTBC\" Movie]\n" + table("Movie", "ratingValue\tdatePublished\tdirector")))
      assert(page.contains("== [\"schema:TVSeries:publisher:JTBC\" TV Series]\n" + table("TVSeries", "ratingValue\tstartDate\tauthor")))
      assert(content(Some("JTBC")).contains(table("TVSeries", "ratingValue\tstartDate\tauthor")))
      assert(!page.contains(""" 1. ["A"]"""))
      assert(!page.contains(""" 1. ["M"]"""))

      assert(page.contains("== [\"schema:Article:publisher:JTBC\" Article]\n<Columns"))
      assert(page.contains(""" 1. ["N"]"""))
    }

    "lists by name, in every class, a value that a query's text cannot hold" in {
      Seq("a]]]b", "[[[a", "today").foreach { value =>
        val page = everyClass(value, Seq(row("A", value), CalculatedSchemaOrg("M", "Movie", "publisher", value)))

        assert(!page.contains("#!Query"), value)
        assert(page.contains(""" 1. ["A"]"""), value)
        assert(page.contains(""" 1. ["M"]"""), value)
      }
    }

    "links a class's heading for a value that holds a quote, too" in {
      val value = "Benjamin \"Ben\" Whittaker"

      assert(everyClass(value, Seq(row("A", value))).contains(
        """== [schema:TVSeries:publisher:Benjamin "Ben" Whittaker|TV Series]"""))
    }

    "with no match offers the values under the same name" in {
      assert(everyClass("대한민국", mixed).contains("""["schema:publisher:KBS" KBS]"""))
    }

    "never turns the value from the URL into markup" in {
      assert(!everyClass("[[Html(<b>x</b>)]]", mixed).contains("[[Html"))
    }
  }

  "a class's properties" - {
    "link to the class's page of each, counting pages once" in {
      val section = DefaultPageLogic.schemaClassPropertiesSection("TVSeries", Seq("A" -> "publisher", "A" -> "actor", "B" -> "actor", "B" -> "actor"))

      assert(section.linesIterator.next() === "== Properties")
      assert(section.linesIterator.filter(_.startsWith(" 1. ")).toSeq === Seq(
        """ 1. ["schema:TVSeries:actor" Actor] (2)""",
        """ 1. ["schema:TVSeries:publisher" Publisher] (1)"""))
    }

    "leave out a label the vocabulary does not have" in {
      assert(DefaultPageLogic.schemaClassPropertiesSection("Movie", Seq("A" -> "Cinematography")) === "")
    }
  }

  // Until 2026-12-26 a class's lists had the pages that name that very class. A restaurant's page
  // says Restaurant and nothing more, so the page of Place was empty.
  "a class stands for those under it as well" - {
    def is(page: String, cls: String) = CalculatedSchemaOrg(page, cls, "", s"schema:$cls")
    def at(page: String, cls: String, address: String) = CalculatedSchemaOrg(page, cls, "address", address)

    "on its own page: its own pages, then those of each class under it, the one with the most first" in {
      val section = DefaultPageLogic.schemaClassPagesSection("Place", Seq(
        is("Seoul", "City"), is("Rice", "Restaurant"), is("Noodles", "Restaurant"), is("Moon", "Place"), is("Busan", "City"), is("Bread", "Restaurant"), is("Green", "Park")))

      assert(section.linesIterator.filter(line => line.startsWith("==") || line.startsWith(" 1. ")).toSeq === Seq(
        "== Pages (7) == #Pages",
        // Not #Place, which is the id of the title of the page this is on.
        """=== ["schema:Place" Place] (1) === #Place-Own""", """ 1. ["Moon"]""",
        """=== ["schema:Restaurant" Restaurant] (3) === #Restaurant""", """ 1. ["Bread"]""", """ 1. ["Noodles"]""", """ 1. ["Rice"]""",
        """=== ["schema:City" City] (2) === #City""", """ 1. ["Busan"]""", """ 1. ["Seoul"]""",
        """=== ["schema:Park" Park] (1) === #Park""", """ 1. ["Green"]"""))
    }

    // Under «Pages (976)» with no heading of their own, the 38 of CreativeWork read as all of them.
    "its own pages have no heading when no class under it has any" in {
      assert(DefaultPageLogic.schemaClassPagesSection("Place", Seq(is("Moon", "Place"), is("Star", "Place"))) ===
        "== Pages (2) == #Pages\n" + logics.wikis.WikiSnippet.pageColumns(Seq("Moon", "Star")))
    }

    // SoftwareApplication and SoftwareSourceCode, as 27 pages of aha00a.com are.
    "and a page that is two of them is under both, and counted once" in {
      val section = DefaultPageLogic.schemaClassPagesSection("CreativeWork", Seq(is("Git", "SoftwareApplication"), is("Git", "SoftwareSourceCode")))

      assert(section.contains("== Pages (1) == #Pages"))
      assert(section.contains("""=== ["schema:SoftwareApplication" Software Application] (1) === #SoftwareApplication"""))
      assert(section.contains("""=== ["schema:SoftwareSourceCode" Software Source Code] (1) === #SoftwareSourceCode"""))
    }

    "with names alone under it, of a rated class too, and a rated class's own page the table it was" in {
      val films = DefaultPageLogic.schemaClassPagesSection("CreativeWork", Seq(is("Film", "Movie")))
      assert(films.contains("""=== ["schema:Movie" Movie] (1) === #Movie"""))
      assert(films.contains(""" 1. ["Film"]"""))
      assert(!films.contains("#!Query"))

      assert(DefaultPageLogic.schemaClassPagesSection("Movie", Seq(is("Film", "Movie"), is("Other", "Movie"))) ===
        "== Pages (2) == #Pages\n[[[#!Query Movie\nshow\tratingValue\tdatePublished\tdirector\nsort\tratingValue\tdesc\nlimit\t500\n]]]")
    }

    "with none, of any of them, says 0" in {
      assert(DefaultPageLogic.schemaClassPagesSection("Volcano", Seq()).trim === "== Pages (0) == #Pages")
    }

    // Each row's page is another, so that a count is told from a count of rows.
    val rows = Seq(
      at("Moon", "Place", "Sky"), at("Star", "Restaurant", "Sky"),
      at("Rice", "Restaurant", "Seoul"), at("Noodles", "Restaurant", "Seoul"),
      at("Hall", "CityHall", "Busan"), at("Bread", "Restaurant", "Busan"),
      at("Clinic", "Hospital", "Daegu"), at("Soup", "Restaurant", "Daegu"), at("Someone", "Person", "Daegu"),
      at("Nobody", "Person", "Jeju"),
    )
    def places(value: Option[String]) = DefaultPageLogic.schemaFacetPageContent(SchemaFacet(Some("Place"), "address", value), rows)

    // The same pages have an address already, in all but the last case. Named with Place, every value
    // of every class under it would be one address more for the crawlers that follow each.
    "on the page of a property, where a value leads to the page that has its pages" in {
      val page = places(None)

      // Place has it itself.
      assert(page.contains(""" 1. ["schema:Place:address:Sky" Sky] (2)"""))
      // One class under it has it.
      assert(page.contains(""" 1. ["schema:Restaurant:address:Seoul" Seoul] (2)"""))
      // Two have it, and no page outside Place.
      assert(page.contains(""" 1. ["schema:address:Busan" Busan] (2)"""))
      // Two have it, and a person, who is no place.
      assert(page.contains(""" 1. ["schema:Place:address:Daegu" Daegu] (2)"""))
      assert(!page.contains("Jeju"))
    }

    "on the page of a value, with a heading for each class under it that leads to that class's own" in {
      val page = places(Some("Daegu"))

      assert(page.linesIterator.filter(line => line.startsWith("== ") || line.startsWith(" 1. ")).toSeq === Seq(
        """== ["schema:Hospital:address:Daegu" Hospital] (1) == #Hospital""", """ 1. ["Clinic"]""",
        """== ["schema:Restaurant:address:Daegu" Restaurant] (1) == #Restaurant""", """ 1. ["Soup"]"""))
      assert(page.contains("""["schema:Place:address" All values]"""))

      assert(places(Some("Sky")).linesIterator.filter(line => line.startsWith("== ") || line.startsWith(" 1. ")).toSeq === Seq(
        """== ["schema:Place:address:Sky" Place] (1) == #Place-Own""", """ 1. ["Moon"]""",
        """== ["schema:Restaurant:address:Sky" Restaurant] (1) == #Restaurant""", """ 1. ["Star"]"""))
    }

    "on the page of a value, where a rated class under it has its table" in {
      val page = DefaultPageLogic.schemaFacetPageContent(SchemaFacet(Some("CreativeWork"), "inLanguage", Some("ko")), Seq(CalculatedSchemaOrg("Film", "Movie", "inLanguage", "ko")))

      assert(page.contains("== [\"schema:Movie:inLanguage:ko\" Movie] (1) == #Movie\n[[[#!Query Movie\nwhere\tinLanguage\t=\tko\n"))
    }

    "and a value no page of the class has offers those its pages have" in {
      val page = places(Some("Jeju"))

      assert(page.contains("No page has this value."))
      assert(page.contains(""" 1. ["schema:Restaurant:address:Seoul" Seoul] (2)"""))
      assert(!page.contains("Nobody"))
    }
  }

  "the classes over a class" - {
    "are a line, from the widest down to it, each a link to its own page" in {
      assert(DefaultPageLogic.schemaClassPaths("OperatingSystem") ===
        """["schema:Thing" Thing] › ["schema:CreativeWork" Creative Work] › ["schema:SoftwareApplication" Software Application] › ["schema:OperatingSystem" Operating System]""" + "\n")
    }

    "are a line for each way down to it, a paragraph each" in {
      val paths = DefaultPageLogic.schemaClassPaths("Hospital").split("\n\n").map(_.split(" › ").map(_.replaceAll("^\\[\"schema:|\" .*$", "").trim).toSeq).toSeq

      assert(paths.size === 4)
      paths.foreach(path => assert(path.head === "Thing" && path.last === "Hospital", path))
      Seq("CivicStructure", "EmergencyService", "MedicalOrganization").foreach(parent => assert(paths.exists(_.contains(parent)), parent))
    }

    "are nothing for a class that is under none" in {
      assert(DefaultPageLogic.schemaClassPaths("Thing") === "")
    }
  }

  // Until 2026-12-19 each value was a heading with the names of its pages under it. A property most
  // pages have was then every page's name over again, under as many headings as it has values: on a
  // wiki of films the page of `character` was 3.8MB under 4,660 headings and took three seconds.
  "the property's page" - {
    "lists the values, sorted, each a link to the page of its pages and with how many those are" in {
      val page = content(None)

      assert(page.contains(""" 1. ["schema:TVSeries:publisher:JTBC" JTBC] (2)"""))
      assert(page.contains(""" 1. ["schema:TVSeries:publisher:KBS" KBS] (1)"""))
      assert(page.indexOf("JTBC] (2)") < page.indexOf("KBS] (1)"))
    }

    "writes no page's name, and no heading for a value" in {
      val page = content(None)

      Seq("A", "B", "C").foreach(name => assert(!page.contains(s"""["$name"]"""), name))
      assert(!page.linesIterator.exists(_.startsWith("==")))
    }

    "counts a page once, however many of its blocks hold the value" in {
      assert(content(None, Seq(row("B", "JTBC"), row("B", "JTBC"), row("C", "JTBC"))).contains("JTBC] (2)"))
    }

    // A value is whatever a page wrote, and is linked in the form that can hold it (WikiSnippet.pageLink).
    // Until 2026-12-26 a value with a bracket was text, and the link of an address went nowhere: a
    // name with `://` in it is read as an address, `schema:TVSeries:publisher:https://...` too.
    "links a value whatever it holds" in {
      Seq(
        "Benjamin \"Ben\" Whittaker" -> """[schema:TVSeries:publisher:Benjamin "Ben" Whittaker|Benjamin "Ben" Whittaker]""",
        "https://example.com/a|b" -> """[[Html(<a href="/w/schema:TVSeries:publisher:https:%2F%2Fexample.com%2Fa%7Cb" rel="nofollow">https://example.com/a|b</a>)]]""",
        "a]b" -> """[[Html(<a href="/w/schema:TVSeries:publisher:a%5Db" rel="nofollow">a&#93;b</a>)]]""",
        "a\"b|c" -> """[[Html(<a href="/w/schema:TVSeries:publisher:a%22b%7Cc" rel="nofollow">a"b|c</a>)]]""",
        "[[Html(<b>x</b>)]]" -> """[[Html(<a href="/w/schema:TVSeries:publisher:%5B%5BHtml(%3Cb%3Ex%3C%2Fb%3E&#41;%5D%5D" rel="nofollow">&#91;&#91;Html(&lt;b&gt;x&lt;/b&gt;&#41;&#93;&#93;</a>)]]""",
      ).foreach { case (value, link) => assert(content(None, Seq(row("B", value))).contains(s" 1. $link (1)"), value) }
    }

    "with no rows says so" in {
      assert(content(None, Seq()).contains("No page has this property."))
    }
  }

  // schema.org names another term in a description as [[term]]: 352 of the vocabulary's descriptions
  // do. Until 2026-12-19 the page of a term drew the brackets as they are written.
  "what schema.org says of a term" - {
    // An anchor, which is drawn the same in Markdown and in the HTML some descriptions are. A
    // Markdown link was text inside a <p>: «the [name](/w/schema:name) of the incentive».
    "links a term it names to that term's page" in {
      assert(DefaultPageLogic.withTermsLinked("For other kinds of [[CreativeWork]], [[contentLocation]] may be more applicable.") ===
        """For other kinds of <a href="/w/schema:CreativeWork">CreativeWork</a>, <a href="/w/schema:contentLocation">contentLocation</a> may be more applicable.""")
      assert(DefaultPageLogic.withTermsLinked("<p>contains the [[name]] of the incentive</p>") ===
        """<p>contains the <a href="/w/schema:name">name</a> of the incentive</p>""")
    }

    // One of the terms it names is not in the vocabulary.
    "leaves as its word a term that has no page" in {
      assert(!DefaultPageLogic.isDefined("schema:relatedMediaReview"))
      assert(DefaultPageLogic.withTermsLinked("see [[relatedMediaReview]] for it") === "see relatedMediaReview for it")
    }

    // The description of SatiricalArticle. The brackets are the words of a Markdown link there,
    // not a term's, and taking them for one left the address on the page as text.
    "leaves a Markdown link whose words are in brackets as it is written" in {
      val written = "An [[Article]] whose content is primarily [[satirical]](https://en.wikipedia.org/wiki/Satire) in nature"

      assert(DefaultPageLogic.withTermsLinked(written) ===
        """An <a href="/w/schema:Article">Article</a> whose content is primarily [[satirical]](https://en.wikipedia.org/wiki/Satire) in nature""")
    }

    "links exactly the terms whose page exists" in {
      Seq("Monday", "Text", "DayOfWeek", "relatedMediaReview").foreach { term =>
        val linked = DefaultPageLogic.withTermsLinked(s"[[$term]]") === s"""<a href="/w/schema:$term">$term</a>"""
        assert(linked === DefaultPageLogic.isDefined(s"schema:$term"), term)
      }
    }
  }

  "the page of a property in every class" - {
    val mixed = Seq(row("A", "JTBC"), row("B", "JTBC"), row("C", "KBS"), CalculatedSchemaOrg("M", "Movie", "publisher", "JTBC"))

    "has a heading for each class, and under it that class's values with their counts" in {
      val page = DefaultPageLogic.schemaPropertyValuesByClass("publisher", mixed)

      assert(page.contains("== [\"schema:Movie:publisher\" Movie]\n"))
      assert(page.contains("== [\"schema:TVSeries:publisher\" TV Series]\n"))
      assert(page.indexOf("Movie]") < page.indexOf("TV Series]"))
      assert(page.contains(""" 1. ["schema:Movie:publisher:JTBC" JTBC] (1)"""))
      assert(page.contains(""" 1. ["schema:TVSeries:publisher:JTBC" JTBC] (2)"""))
      assert(page.contains(""" 1. ["schema:TVSeries:publisher:KBS" KBS] (1)"""))
    }

    "writes no page's name, and no heading for a value" in {
      val page = DefaultPageLogic.schemaPropertyValuesByClass("publisher", mixed)

      Seq("A", "B", "C", "M").foreach(name => assert(!page.contains(s"""["$name"]"""), name))
      assert(!page.contains("==="))
    }
  }
}
