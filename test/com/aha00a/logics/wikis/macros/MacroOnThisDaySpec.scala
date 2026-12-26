package com.aha00a.logics.wikis.macros

import com.aha00a.tests.provider.EmptyContextWikiPage
import logics.ScreenLanguage.Language
import logics.ScreenLanguage.Text
import logics.wikis.ExtractConvertInjectMacro
import logics.wikis.RenderingMode
import logics.wikis.macros.MacroOnThisDay
import logics.wikis.macros.MacroOnThisDay.Day
import logics.wikis.macros.MacroOnThisDay.DayPage
import logics.wikis.macros.MacroOnThisDay.Entry
import models.ContextWikiPage
import models.tables.CalculatedLink
import models.tables.CalculatedSchemaOrg
import org.scalatest.freespec.AnyFreeSpec

import java.time.LocalDate

/**
 * The parts of `OnThisDay` that do not need a database: which day a call is about, how the rows
 * the database returns become a list, and how an entry and a day are drawn. Reading the rows is not
 * covered here. The links are drawn without the page-name set, as the macro draws them, so none is
 * marked missing.
 */
class MacroOnThisDaySpec extends AnyFreeSpec with EmptyContextWikiPage {
  private def on(name: String, today: LocalDate = LocalDate.of(2026, 10, 24)): ContextWikiPage =
    new ContextWikiPage(Seq(name), RenderingMode.Normal).at(today)

  "which day" - {
    // Which days, by month and day, and the one a card is about.
    def monthDays(argument: String, context: ContextWikiPage) = MacroOnThisDay.days(argument)(context).map(_.map(d => (if (d.isMain) "*" else "") + d.monthDay))

    "an explicit --MM-DD is that day, by itself" in {
      assert(MacroOnThisDay.days("--10-23")(on("Anything")) === Some(Seq(Day("10", "23", countedFrom = Some(2026)))))
    }

    "an explicit full date is its month and day, the year ignored" in {
      assert(MacroOnThisDay.days("1815-12-10")(on("Anything")) === Some(Seq(Day("12", "10", countedFrom = Some(2026)))))
    }

    "no argument on a day page is that page's day by itself, not today, and says the year" in {
      assert(MacroOnThisDay.days("")(on("2020-01-04")) === Some(Seq(Day("01", "04"))))
      assert(MacroOnThisDay.days("2020-01-04")(on("2020-01-04")) === Some(Seq(Day("01", "04"))))
    }

    "no argument on a --MM-DD page is that page's day, with the day before and the day after" in {
      assert(MacroOnThisDay.days("")(on("--03-05")) === Some(Seq(
        Day("03", "04", Some(Text("전날", "the day before")), countedFrom = Some(2026)),
        Day("03", "05", isMain = true, countedFrom = Some(2026)),
        Day("03", "06", Some(Text("다음 날", "the day after")), countedFrom = Some(2026)))))
    }

    "the days beside a --MM-DD run across the ends of months and years, with February 29th among them" in {
      assert(monthDays("", on("--03-01")) === Some(Seq("02-29", "*03-01", "03-02")))
      assert(monthDays("", on("--02-29")) === Some(Seq("02-28", "*02-29", "03-01")))
      assert(monthDays("", on("--12-31")) === Some(Seq("12-30", "*12-31", "01-01")))
      assert(monthDays("", on("--02-30")) === Some(Seq("02-30")))
    }

    "no argument on any other page is today, with the day before and the day after, zero-padded" in {
      assert(MacroOnThisDay.days("")(on("FrontPage", LocalDate.of(2026, 3, 5))) === Some(Seq(
        Day("03", "04", Some(Text("어제", "yesterday")), countedFrom = Some(2026)),
        Day("03", "05", Some(Text("오늘", "today")), isMain = true, countedFrom = Some(2026)),
        Day("03", "06", Some(Text("내일", "tomorrow")), countedFrom = Some(2026)))))
    }

    "the days around today run across a month's end, by the calendar of today's year" in {
      assert(monthDays("", on("FrontPage", LocalDate.of(2026, 3, 1))) === Some(Seq("02-28", "*03-01", "03-02")))
      assert(monthDays("", on("FrontPage", LocalDate.of(2028, 3, 1))) === Some(Seq("02-29", "*03-01", "03-02")))
      assert(monthDays("", on("FrontPage", LocalDate.of(2026, 12, 31))) === Some(Seq("12-30", "*12-31", "01-01")))
    }

    "how long ago is counted from the day, which across a new year is not in today's" in {
      assert(MacroOnThisDay.days("")(on("FrontPage", LocalDate.of(2026, 12, 31))).map(_.flatMap(_.countedFrom)) === Some(Seq(2026, 2026, 2027)))
    }

    "[[OnThisDay]] without parentheses reads as an empty argument" in {
      assert(MacroOnThisDay.days(null)(on("--03-01")) === MacroOnThisDay.days("")(on("--03-01")))
    }

    "an impossible month or day is not a day" in {
      assert(MacroOnThisDay.days("--13-01")(on("Anything")) === None)
      assert(MacroOnThisDay.days("--10-32")(on("Anything")) === None)
      assert(MacroOnThisDay.days("October 23")(on("Anything")) === None)
    }

    "a bad argument is an argument error rather than today" in {
      val html = MacroOnThisDay.toHtmlString("not-a-day")(on("Anything"))

      assert(html === """<div class="error">Argument Error - [[OnThisDay(not-a-day)]]</div>""")
    }
  }

  "entries" - {
    def row(page: String, prop: String, value: String, cls: String = "Person") = CalculatedSchemaOrg(page, cls, prop, value)

    "run newest first, with the year-less ones after the dated ones" in {
      val entries = MacroOnThisDay.toEntries(Seq(
        row("Me", "birthDate", "--10-23"),
        row("Ada", "birthDate", "1815-10-23"),
        row("Old", "deathDate", "1066-10-23"),
        row("Bee", "birthDate", "1815-10-23"),
      ))

      assert(entries === Seq(
        Entry(Some("1815-10-23"), Seq("birthDate"), "Ada", "Person"),
        Entry(Some("1815-10-23"), Seq("birthDate"), "Bee", "Person"),
        Entry(Some("1066-10-23"), Seq("deathDate"), "Old", "Person"),
        Entry(None, Seq("birthDate"), "Me", "Person"),
      ))
    }

    "have a page once a date, whatever number of classes it declares" in {
      val entries = MacroOnThisDay.toEntries(Seq(
        row("Ada", "birthDate", "1815-10-23", cls = "Thing"),
        row("Ada", "birthDate", "1815-10-23", cls = "Person"),
      ))

      assert(entries === Seq(Entry(Some("1815-10-23"), Seq("birthDate"), "Ada", "Person")))
    }

    "have a page once a date, whatever number of properties hold it, in the order they come about" in {
      val entries = MacroOnThisDay.toEntries(Seq("endDate", "datePublished", "dateOfNothing", "startDate")
        .map(row("Series", _, "2020-10-23", cls = "TVSeries")))

      assert(entries === Seq(Entry(Some("2020-10-23"), Seq("startDate", "datePublished", "endDate", "dateOfNothing"), "Series", "TVSeries")))
    }

    "have a page twice that has the day in two years" in {
      val entries = MacroOnThisDay.toEntries(Seq(row("Ada", "birthDate", "1815-10-23"), row("Ada", "deathDate", "1852-10-23")))

      assert(entries.map(e => e.date -> e.props) === Seq(Some("1852-10-23") -> Seq("deathDate"), Some("1815-10-23") -> Seq("birthDate")))
    }

    "ignore a property that is not a date, as the Schema renderer does, and a value that is none" in {
      assert(MacroOnThisDay.toEntries(Seq(row("Ada", "description", "1815-10-23"), row("Ada", "birthDate", "18ab-10-23"))).isEmpty)
    }
  }

  "drawn" - {
    val film = Entry(Some("2017-12-20"), Seq("datePublished"), "Some Film", "Movie")
    val today = LocalDate.of(2026, 12, 20)

    def poster(e: Entry, picture: Option[String] = None, countedFrom: Option[Int] = Some(today.getYear), language: Language = Language.Korean) =
      MacroOnThisDay.toPoster(e, picture, countedFrom, language)(on("FrontPage", today))
    def dayPoster(page: DayPage, countedFrom: Option[Int] = Some(today.getYear)) =
      MacroOnThisDay.toPoster(page, countedFrom, Language.Korean)(on("FrontPage", today))
    def posters(entries: Seq[Entry], dayPages: Seq[DayPage] = Seq(), countedFrom: Option[Int] = Some(today.getYear), language: Language = Language.Korean) =
      MacroOnThisDay.toPosters(entries, dayPages, _ => None, countedFrom, language)(on("FrontPage", today))

    "a page's name goes to it, and what the day is to it to the pages that have the property" in {
      val html = poster(film)

      assert(html.contains("""<div class="name"><a href="/w/Some%20Film" rel="nofollow">Some Film</a></div>"""))
      assert(html.contains("""<a href="/w/schema:datePublished" title=""""))
      assert(html.contains(""">공개</a>&nbsp;· """))
    }

    "a property schema.org does not know is its name, not a link" in {
      assert(poster(film.copy(props = Seq("dateOfNothing"))).contains("""<div class="what">dateOfNothing&nbsp;· """))
    }

    "an entry without a year says nothing of when" in {
      val undated = Entry(None, Seq("birthDate"), "Me", "Person")

      assert(poster(undated).endsWith(""">출생</a></div></div>"""))
      assert(poster(undated, countedFrom = None) === poster(undated))
    }

    "a day by itself has the year in place of how long ago" in {
      assert(poster(film, countedFrom = None).contains("""&nbsp;· <a href="/w/2017-12-20" rel="nofollow">2017</a></div>"""))
      assert(dayPoster(DayPage("2017-12-20", "", None), countedFrom = None).endsWith("""<div class="name"><a href="/w/2017-12-20" rel="nofollow">2017</a></div></div>"""))
    }

    "how long ago is in the reader's language, a year to come too, and goes to that date's page" in {
      assert(poster(film).contains("""&nbsp;· <a href="/w/2017-12-20" rel="nofollow">9년 전</a>"""))
      val said = Seq(2017, 2025, 2026, 2028).map(year => MacroOnThisDay.saidAgo(year, 2026, _: Language))
      assert(said.map(_(Language.Korean)) === Seq("9년 전", "1년 전", "올해", "2년 뒤"))
      assert(said.map(_(Language.English)) === Seq("9 years ago", "1 year ago", "this year", "in 2 years"))
    }

    "a picture takes itself out when it does not come, and leaves the mark that is there without one" in {
      val without = """<a class="picture schema-link schema-movie" href="/w/Some%20Film" rel="nofollow" tabindex="-1" aria-hidden="true"></a>"""

      assert(poster(film).contains(without))
      assert(poster(film, Some("https://pictures.test/a.png?b=1&c=\"")).contains(without.replace("></a>",
        """><img src="https://pictures.test/a.png?b=1&amp;c=&quot;" alt="" loading="lazy" onerror="this.remove()"/></a>""")))
    }

    "a day page's words are in the picture's place when it has none, and under the rest when it has" in {
      val name = """<div class="name"><a href="/w/2017-12-20" rel="nofollow">2017</a></div><div class="what"><a href="/w/2017-12-20" rel="nofollow">9년 전</a></div>"""

      assert(dayPoster(DayPage("2017-12-20", "비 <b>가", None)) ===
        s"""<div class="poster dayPage"><a class="picture" href="/w/2017-12-20" rel="nofollow" tabindex="-1"><span class="words">비 &lt;b&gt;가</span></a>$name</div>""")
      val pictured = dayPoster(DayPage("2017-12-20", "비 <b>가", Some("https://pictures.test/a.png")))
      assert(pictured.contains("""<a class="picture" href="/w/2017-12-20" rel="nofollow" tabindex="-1" aria-hidden="true"><img src="https://pictures.test/a.png" """))
      assert(pictured.endsWith(s"""$name<div class="words">비 &lt;b&gt;가</div></div>"""))
      assert(dayPoster(DayPage("2017-12-20", "", None)).contains("""aria-hidden="true"></a>"""))
    }

    "a day's month and day go to that day's own list; the word beside it, in the reader's language, goes nowhere" in {
      def day(word: Option[Text], isMain: Boolean = false, language: Language = Language.Korean) = MacroOnThisDay.toDay(Day("12", "20", word, isMain), "(posters)", language)(on("FrontPage", today))

      assert(day(Some(Text("어제", "yesterday"))) === """<div class="day"><span class="when"><b>어제</b> <a href="/w/--12-20" rel="nofollow">12-20</a></span>(posters)</div>""")
      assert(day(Some(Text("어제", "yesterday")), language = Language.English).contains("<b>yesterday</b> "))
      assert(day(None, isMain = true) === """<div class="day main"><span class="when"><a href="/w/--12-20" rel="nofollow">12-20</a></span>(posters)</div>""")
    }

    "a day with nothing on it is not drawn, and no card when there is none" in {
      assert(posters(Seq()) === "")
      assert(MacroOnThisDay.toDay(Day("12", "20", isMain = true), "", Language.Korean)(on("FrontPage", today)) === "")
      assert(MacroOnThisDay.toCard(Seq("", "", "")) === "")
    }

    "the newest is first, day page or not; on one date the day page is last, and what has no year is at the end" in {
      val undated = Entry(None, Seq("birthDate"), "Somebody", "Person")
      val names = """<div class="name"><a [^>]*>([^<]+)</a>""".r.findAllMatchIn(posters(Seq(film, undated), Seq("2021-12-20", "2017-12-20", "2009-12-20").map(DayPage(_, "", None)))).map(_.group(1)).toSeq
      assert(names === Seq("2021", "Some Film", "2017", "2009", "Somebody"))
    }

    "each says how long ago it was" in {
      assert(""">([^<]+)</a></div>""".r.findAllMatchIn(posters(Seq(film), Seq(DayPage("2021-12-20", "", None)))).map(_.group(1)).toSeq === Seq("2021", "5년 전", "Some Film", "9년 전"))
    }

    "a page's name is text, whatever it is" in {
      val html = poster(Entry(Some("2017-12-20"), Seq("datePublished"), "<b>&\"", "Movie"))

      assert(!html.contains("<b>"))
      assert(html.contains("&lt;b&gt;&amp;"))
    }
  }

  "a day page" - {
    val pictures = Map("Film" -> "film.png", "Later" -> "later.png", "Attached" -> "a.png", "2017-12-20" -> "own.png")
    def link(dst: String, alias: String = "") = CalculatedLink("2019-12-20", dst, alias)
    def read(description: String, links: Seq[CalculatedLink] = Seq(), date: String = "2019-12-20") = MacroOnThisDay.toDayPage(date, description, links, pictures.get)

    "says what it says, without its own date and weekday, in either language" in {
      assert(Seq("2019-12-20 금 비가 오다.", "2019-12-20 Fri 비가 오다.", "2019-12-20 비가 오다.", "비가 오다.").map(read(_).words).distinct === Seq("비가 오다."))
      assert(read("2019-12-20 금").words === "")
      assert(read("2019-12-20 금요일에 만나다.").words === "금요일에 만나다.")
      assert(read("2019-12-20 월 결산.").words === "월 결산.")
    }

    "says it without the dates of the links around it, which a description made before 2026-12-27 begins with" in {
      val around = (17 to 23).map(d => s"2019-12-$d") ++ Seq.fill(4)("2019-12-20")

      assert(read((around ++ Seq("2019-12-20", "금", "2019-12-31", "까지 쉬다.")).mkString(" ")).words === "2019-12-31 까지 쉬다.")
      assert(read(around.mkString(" ")).words === "")
    }

    "has the picture of the page it speaks of first, by the words its link is drawn with" in {
      val links = Seq(link("Attached"), link("Film", "그 영화"), link("Later"), link("No Picture", "비가"))

      assert(read("2019-12-20 금 비가 오다. 그 영화 보다. Later 읽다.", links).picture === Some("film.png"))
      assert(read("2019-12-20 금 Later 읽다. 그 영화 보다.", links).picture === Some("later.png"))
      assert(read("2019-12-20 금 비가 오다.", links).picture === Some("a.png"))
      assert(read("2019-12-20 금 비가 오다.", Seq(link("No Picture"))).picture === None)
    }

    "has its own picture before any other's" in {
      assert(read("", Seq(link("Film")), "2017-12-20").picture === Some("own.png"))
    }
  }

  "is registered, so the editor offers it and a page can call it" in {
    assert(ExtractConvertInjectMacro.macroNames.contains("OnThisDay"))
  }
}
