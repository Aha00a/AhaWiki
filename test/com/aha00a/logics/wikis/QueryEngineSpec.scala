package com.aha00a.logics.wikis

import logics.wikis.QueryEngine
import logics.wikis.QueryEngine.Spec
import org.scalatest.freespec.AnyFreeSpec

import java.time.LocalDate

/**
 * What `#!Query` asks of the data, apart from the database and from HTML.
 *
 * The cases that matter are the ones a person would get wrong without noticing: a property with
 * two values, a date written with no year, a page that lacks the property being sorted on, and a
 * line typed wrongly that must say so instead of matching nothing.
 */
class QueryEngineSpec extends AnyFreeSpec {
  private val today = LocalDate.of(2026, 10, 24)

  private def spec(lines: Seq[String]*): Spec =
    QueryEngine.parse(Seq("Person"), lines).fold(e => fail(e), identity)

  private val facts: Map[String, Map[String, Seq[String]]] = Map(
    "Ada" -> Map("birthDate" -> Seq("1815-10-23", "1815-10"), "birthPlace" -> Seq("London"), "score" -> Seq("9")),
    "Me" -> Map("birthDate" -> Seq("--10-23"), "score" -> Seq("10")),
    "Grace" -> Map("birthDate" -> Seq("1906-12-09"), "birthPlace" -> Seq("New York"), "score" -> Seq("2")),
    "NoDate" -> Map("birthPlace" -> Seq("Nowhere")),
  )
  private val inClass = Some(facts.keySet)

  private def names(s: Spec): Seq[String] = QueryEngine.run(s, facts, inClass, today).rows.map(_.page)

  "where" - {
    "= holds when any value is equal, whatever the case" in {
      assert(names(spec(Seq("where", "birthPlace", "=", "london"))) === Seq("Ada"))
    }

    "!= holds when no value is equal, which includes a page without the property" in {
      assert(names(spec(Seq("where", "birthPlace", "!=", "London"))) === Seq("Grace", "Me", "NoDate"))
    }

    "~ is a case-insensitive contains" in {
      assert(names(spec(Seq("where", "birthPlace", "~", "york"))) === Seq("Grace"))
    }

    "has and none test only whether the property is there" in {
      assert(names(spec(Seq("where", "birthDate", "has"))) === Seq("Ada", "Grace", "Me"))
      assert(names(spec(Seq("where", "birthDate", "none"))) === Seq("NoDate"))
    }

    "md matches the same month and day in any year, or in none" in {
      assert(names(spec(Seq("where", "birthDate", "md", "--10-23"))) === Seq("Ada", "Me"))
    }

    "md today means today's month and day" in {
      assert(names(spec(Seq("where", "birthDate", "md", "today"))) === Seq.empty)
      val onTheDay = LocalDate.of(2026, 10, 23)
      assert(QueryEngine.run(spec(Seq("where", "birthDate", "md", "today")), facts, inClass, onTheDay).rows.map(_.page) === Seq("Ada", "Me"))
    }

    "compares numbers as numbers, not as text" in {
      // As text "10" < "9"; as numbers it is the other way round.
      assert(names(spec(Seq("where", "score", ">", "5"))) === Seq("Ada", "Me"))
    }

    "compares ISO dates as dates" in {
      assert(names(spec(Seq("where", "birthDate", ">=", "1900-01-01"))) === Seq("Grace"))
    }

    "compares a year written alone with a date as text, so the year comes where it belongs" in {
      // `1923` reads as a number and `1910-08-29` does not. Until 2026-12-17 a number came before
      // any text, so a year was earlier than every date: 1923 was not after 1910-08-29, and every
      // date was after 1988.
      val works = Map(
        "Year1923" -> Map("k" -> Seq("1923")),
        "Year1997" -> Map("k" -> Seq("1997")),
        "Date1979" -> Map("k" -> Seq("1979-12-12", "1979-12")),
        "Date2017" -> Map("k" -> Seq("2017-05-25", "2017-05")),
      )
      def pages(lines: Seq[String]*): Seq[String] = QueryEngine.run(spec(lines: _*), works, Some(works.keySet), today).rows.map(_.page)

      assert(pages(Seq("where", "k", ">=", "1910-08-29"), Seq("where", "k", "<", "1945-08-15")) === Seq("Year1923"))
      assert(pages(Seq("where", "k", ">=", "1988")) === Seq("Date2017", "Year1997"))
      assert(pages(Seq("where", "k", "<", "1988")) === Seq("Date1979", "Year1923"))
    }

    "asks a date of the date, not of the year-month kept beside it" in {
      // `#!Schema` stores `1980-05-18` as itself and as `1980-05`. Until 2026-12-18 the month was
      // compared too, and `1980-05` is before `1980-05-17`, so a page of the 18th was before the 17th.
      val works = Map(
        "The17th" -> Map("k" -> Seq("1980-05", "1980-05-17")),
        "The18th" -> Map("k" -> Seq("1980-05", "1980-05-18")),
        "MayOnly" -> Map("k" -> Seq("1980-05")),
      )
      def pages(lines: Seq[String]*): Seq[String] = QueryEngine.run(spec(lines: _*), works, Some(works.keySet), today).rows.map(_.page)

      assert(pages(Seq("where", "k", "<", "1980-05-17")) === Seq("MayOnly"))
      assert(pages(Seq("where", "k", "<=", "1980-05-17")) === Seq("MayOnly", "The17th"))
      assert(pages(Seq("where", "k", ">", "1980-05-17")) === Seq("The18th"))
      // A question about a month is still answered by the month.
      assert(pages(Seq("where", "k", "<=", "1980-05")) === Seq("MayOnly", "The17th", "The18th"))
      assert(pages(Seq("where", "k", "=", "1980-05")) === Seq("MayOnly", "The17th", "The18th"))
    }

    "two conditions on one property may be met by two of its values, so a start and an end overlap a period" in {
      val works = Map(
        "Span" -> Map("k" -> Seq("1915", "1989"), "tag" -> Seq("KR", "JP", "History")),
        "Before" -> Map("k" -> Seq("1923"), "tag" -> Seq("KR", "History")),
        "After" -> Map("k" -> Seq("1997"), "tag" -> Seq("JP", "History")),
      )
      def pages(lines: Seq[String]*): Seq[String] = QueryEngine.run(spec(lines: _*), works, Some(works.keySet), today).rows.map(_.page)

      assert(pages(Seq("where", "k", ">=", "1948-08-15"), Seq("where", "k", "<", "1960-04-26")) === Seq("Span"))
      assert(pages(Seq("where", "tag", "=", "KR"), Seq("where", "tag", "=", "History")) === Seq("Before", "Span"))
      assert(pages(Seq("where", "tag", "=", "KR"), Seq("where", "tag", "=", "JP")) === Seq("Span"))
    }

    "all conditions must hold" in {
      assert(names(spec(Seq("where", "birthDate", "md", "--10-23"), Seq("where", "birthPlace", "has"))) === Seq("Ada"))
    }
  }

  "ordering" - {
    "is by name when no sort is given" in {
      assert(names(spec(Seq("where", "score", "has"))) === Seq("Ada", "Grace", "Me"))
    }

    "sorts numbers as numbers" in {
      assert(names(spec(Seq("where", "score", "has"), Seq("sort", "score"))) === Seq("Grace", "Ada", "Me"))
    }

    "sorts a column of years and dates together by time" in {
      val works = Map(
        "Year1923" -> Map("k" -> Seq("1923")),
        "Year1997" -> Map("k" -> Seq("1997")),
        "Date1979" -> Map("k" -> Seq("1979-12-12")),
        "Date2017" -> Map("k" -> Seq("2017-05-25")),
      )
      assert(QueryEngine.run(spec(Seq("sort", "k")), works, Some(works.keySet), today).rows.map(_.page) === Seq("Year1923", "Date1979", "Year1997", "Date2017"))
    }

    "sorts dates of one month by their day" in {
      // The names run against the days: until 2026-12-18 the year-month was compared, the two
      // dates were a tie, and a tie is by name.
      val works = Map(
        "A" -> Map("k" -> Seq("2026-09", "2026-09-16")),
        "B" -> Map("k" -> Seq("2026-09", "2026-09-23")),
        "C" -> Map("k" -> Seq("2026-02", "2026-02-11")),
      )
      def pages(direction: String): Seq[String] = QueryEngine.run(spec(Seq("sort", "k", direction)), works, Some(works.keySet), today).rows.map(_.page)
      assert(pages("desc") === Seq("B", "A", "C"))
      assert(pages("asc") === Seq("C", "A", "B"))
    }

    "descending reverses it" in {
      assert(names(spec(Seq("where", "score", "has"), Seq("sort", "score", "desc"))) === Seq("Me", "Ada", "Grace"))
    }

    "puts a page without the sorted property last, whichever way the order runs" in {
      val asc = names(spec(Seq("sort", "score")))
      val desc = names(spec(Seq("sort", "score", "desc")))
      assert(asc.last === "NoDate")
      assert(desc.last === "NoDate")
    }

    "breaks ties by name" in {
      val tied = Map("B" -> Map("k" -> Seq("1")), "A" -> Map("k" -> Seq("1")), "C" -> Map("k" -> Seq("0")))
      val s = spec(Seq("sort", "k", "desc"))
      assert(QueryEngine.run(s, tied, Some(tied.keySet), today).rows.map(_.page) === Seq("A", "B", "C"))
    }
  }

  "group" - {
    "keeps the pages of a group together, groups in order, pages without the property last" in {
      val s = spec(Seq("group", "birthPlace"))
      assert(names(s) === Seq("Ada", "Grace", "Me", "NoDate").sortBy(n => (n match { case "Ada" => "London"; case "Grace" => "New York"; case "NoDate" => "Nowhere"; case _ => "~~" }, n)))
    }

    // What a table and a list draw them from (InterpreterQuery.inGroups).
    "gives each group's value and its rows, both in the order of the rows" in {
      val works = Map(
        "A" -> Map("series" -> Seq("Moon"), "date" -> Seq("2001")),
        "B" -> Map("series" -> Seq("Sun"), "date" -> Seq("2000")),
        "C" -> Map("series" -> Seq("Moon"), "date" -> Seq("1999")),
        "D" -> Map("date" -> Seq("1998")),
      )
      val rows = QueryEngine.run(spec(Seq("group", "series"), Seq("sort", "date")), works, Some(works.keySet), today).rows
      assert(QueryEngine.groups(rows, "series").map { case (group, inGroup) => group -> inGroup.map(_.page) } ===
        Seq(Some("Moon") -> Seq("C", "A"), Some("Sun") -> Seq("B"), None -> Seq("D")))
    }
  }

  "a date is grouped by its month and sorted by its day within the group" in {
    val works = Map(
      "A" -> Map("k" -> Seq("2026-09", "2026-09-16")),
      "B" -> Map("k" -> Seq("2026-09", "2026-09-23")),
      "C" -> Map("k" -> Seq("2026-02", "2026-02-11")),
    )
    val rows = QueryEngine.run(spec(Seq("group", "k"), Seq("sort", "k", "desc")), works, Some(works.keySet), today).rows
    assert(rows.map(r => r.page -> r.first("k")) === Seq("C" -> Some("2026-02"), "B" -> Some("2026-09"), "A" -> Some("2026-09")))
  }

  "limit" - {
    "cuts the rows but still reports how many matched" in {
      val r = QueryEngine.run(spec(Seq("where", "score", "has"), Seq("limit", "2")), facts, inClass, today)
      assert(r.rows.size === 2)
      assert(r.total === 3)
    }

    "is capped" in {
      assert(spec(Seq("where", "score", "has"), Seq("limit", "99999")).limit === QueryEngine.MaxLimit)
    }
  }

  "a class restricts the candidates; without one, where decides" in {
    val outsider = facts + ("Stranger" -> Map("score" -> Seq("1")))
    val s = spec(Seq("where", "score", "has"))
    assert(QueryEngine.run(s, outsider, Some(facts.keySet), today).rows.map(_.page).contains("Stranger") === false)
    assert(QueryEngine.run(s, outsider, None, today).rows.map(_.page).contains("Stranger") === true)
  }

  "props lists what the database has to be asked for, once each" in {
    val s = spec(Seq("where", "score", ">", "1"), Seq("show", "score", "birthPlace"), Seq("sort", "birthPlace"), Seq("group", "birthDate"))
    assert(s.props === Seq("score", "birthPlace", "birthDate"))
  }

  // Whether it has gone out of business, since 2026-12-28: a map draws such a place so (InterpreterMap).
  "a map reads where each page is, its rating and whether it has gone out of business, shown or not" in {
    val map = QueryEngine.parse(Seq("Restaurant"), Seq(Seq("show", "keywords"), Seq("view", "map"))).toOption.get
    assert(map.view === "map")
    assert(map.props === Seq("keywords", "address", "ratingValue", "dissolutionDate"))
    val shown = QueryEngine.parse(Seq("Restaurant"), Seq(Seq("show", "ratingValue", "address"), Seq("view", "map"))).toOption.get
    assert(shown.props === Seq("ratingValue", "address", "dissolutionDate"))
  }

  "displayValues" - {
    "drops a year-month that is only the start of a full date of the same property" in {
      assert(QueryEngine.displayValues(Seq("1972-10", "1972-10-17")) === Seq("1972-10-17"))
    }

    "keeps both when they are different dates" in {
      assert(QueryEngine.displayValues(Seq("1972-10", "1980-01-05")) === Seq("1972-10", "1980-01-05"))
    }

    "keeps a date written with no year, and ordinary values alike" in {
      assert(QueryEngine.displayValues(Seq("--10-23")) === Seq("--10-23"))
      assert(QueryEngine.displayValues(Seq("London", "Lon")) === Seq("London", "Lon"))
    }
  }

  "displayValues keeps a name that is the start of another name" in {
    assert(QueryEngine.displayValues(Seq("Spider", "Spider-Man")) === Seq("Spider", "Spider-Man"))
  }

  "isPlainNumber" - {
    "is a number that names nothing, as a rating does" in {
      Seq("9.0", "10", "7", "660", "-1").foreach(v => assert(QueryEngine.isPlainNumber(v), v))
    }

    "is not a year, a date, or a text with a number in it" in {
      Seq("1923", "1980-05", "1980-05-18", "--10-23", "PT104M", "1987 (Movie)", "").foreach(v => assert(!QueryEngine.isPlainNumber(v), v))
    }
  }

  "parse" - {
    "reports a line it does not know instead of ignoring it" in {
      val r = QueryEngine.parse(Seq("Person"), Seq(Seq("shwo", "name")))
      assert(r.left.exists(_.contains("shwo")))
    }

    "reports a malformed where" in {
      assert(QueryEngine.parse(Seq("Person"), Seq(Seq("where", "score", "???", "1"))).isLeft)
      assert(QueryEngine.parse(Seq("Person"), Seq(Seq("where", "score"))).isLeft)
    }

    "reports a bad limit and a bad view" in {
      assert(QueryEngine.parse(Seq("Person"), Seq(Seq("limit", "many"))).isLeft)
      assert(QueryEngine.parse(Seq("Person"), Seq(Seq("view", "hologram"))).isLeft)
    }

    "refuses a query that would be every page" in {
      assert(QueryEngine.parse(Seq.empty, Seq(Seq("show", "score"))).isLeft)
    }

    "accepts a query with only a where, no class" in {
      assert(QueryEngine.parse(Seq.empty, Seq(Seq("where", "score", "has"))).isRight)
    }
  }

  // The column a table marks as the one its rows are sorted by (InterpreterQuery.renderTable).
  "sortedColumn" - {
    "is the name, upwards, when no sort is named" in {
      assert(spec(Seq("show", "score")).sortedColumn === Some((0, false)))
    }

    "is the shown column of the sort, after the name, and its way" in {
      assert(spec(Seq("show", "score", "birthDate"), Seq("sort", "birthDate", "desc")).sortedColumn === Some((2, true)))
      assert(spec(Seq("show", "score", "birthDate"), Seq("sort", "score")).sortedColumn === Some((1, false)))
    }

    "is none for a sort by a column not shown" in {
      assert(spec(Seq("show", "score"), Seq("sort", "birthDate")).sortedColumn === None)
    }

    "is the order inside each group" in {
      assert(spec(Seq("show", "score"), Seq("sort", "score", "desc"), Seq("group", "birthPlace")).sortedColumn === Some((1, true)))
      assert(spec(Seq("show", "score"), Seq("group", "birthPlace")).sortedColumn === Some((0, false)))
    }

    "is none on a map with groups: they order its table's rows, and it draws none of them" in {
      assert(spec(Seq("show", "score"), Seq("sort", "score"), Seq("group", "birthPlace"), Seq("view", "map")).sortedColumn === None)
      assert(spec(Seq("show", "score"), Seq("sort", "score"), Seq("view", "map")).sortedColumn === Some((1, false)))
    }
  }

  // What a page is (QueryEngine.ClassProp). Its values come with the facts, from the classes the
  // pages declare (InterpreterQuery.answer), so to the engine it is one more property: what it has
  // to know is that the database holds none of that name.
  "class" - {
    val works = Map(
      "Novel" -> Map("class" -> Seq("Book"), "k" -> Seq("1977")),
      "Film" -> Map("class" -> Seq("Movie"), "k" -> Seq("1991")),
      "FilmOfTheSeries" -> Map("class" -> Seq("Movie", "TVSeries"), "k" -> Seq("1992")),
      "Series" -> Map("class" -> Seq("TVSeries"), "k" -> Seq("1991")),
    )
    def of(lines: Seq[String]*): Spec = QueryEngine.parse(Seq("Movie", "TVSeries", "Book"), lines).fold(e => fail(e), identity)
    def pages(lines: Seq[String]*): Seq[String] = QueryEngine.run(of(lines: _*), works, Some(works.keySet), today).rows.map(_.page)

    "is asked of the pages, and is not one of the properties to read" in {
      val shown = of(Seq("show", "class", "k"))
      assert(shown.readsClasses)
      assert(shown.schemaProps === Seq("k"))
      assert(of(Seq("where", "class", "=", "Book")).readsClasses)
      assert(of(Seq("sort", "class")).readsClasses)
      assert(of(Seq("group", "class")).readsClasses)
      assert(!of(Seq("show", "k")).readsClasses)
      assert(of(Seq("show", "k")).schemaProps === Seq("k"))
    }

    "is a condition like any other: a page of two classes is either" in {
      assert(pages(Seq("where", "class", "=", "Book")) === Seq("Novel"))
      assert(pages(Seq("where", "class", "=", "tvseries")) === Seq("FilmOfTheSeries", "Series"))
      assert(pages(Seq("where", "class", "!=", "Movie")) === Seq("Novel", "Series"))
    }

    "orders and groups the pages" in {
      assert(pages(Seq("sort", "class")) === Seq("Novel", "Film", "FilmOfTheSeries", "Series"))
      assert(pages(Seq("group", "class"), Seq("sort", "k", "desc")) === Seq("Novel", "FilmOfTheSeries", "Film", "Series"))
    }

    "is the sorted column when it is shown and sorted by" in {
      assert(of(Seq("show", "class", "k"), Seq("sort", "class", "desc")).sortedColumn === Some((1, true)))
    }
  }
}
