package com.aha00a.logics.wikis.macros

import com.aha00a.tests.provider.EmptyContextWikiPage
import logics.ScreenLanguage.Language
import logics.wikis.ExtractConvertInjectMacro
import logics.wikis.RenderingMode
import logics.wikis.macros.MacroOnThisDay
import logics.wikis.macros.MacroOnThisDay.Day
import logics.wikis.macros.MacroOnThisDay.Entry
import models.ContextWikiPage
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
    "an explicit --MM-DD is that day" in {
      assert(MacroOnThisDay.days("--10-23")(on("Anything")) === Some(Seq(Day("10", "23"))))
    }

    "an explicit full date is its month and day, the year ignored" in {
      assert(MacroOnThisDay.days("1815-12-10")(on("Anything")) === Some(Seq(Day("12", "10"))))
    }

    "no argument on a --MM-DD page is that page's day" in {
      assert(MacroOnThisDay.days("")(on("--03-01")) === Some(Seq(Day("03", "01"))))
    }

    "no argument on a day page is that page's day, not today" in {
      assert(MacroOnThisDay.days("")(on("2020-01-04")) === Some(Seq(Day("01", "04"))))
    }

    "no argument on any other page is today, with the day before and the day after, zero-padded" in {
      assert(MacroOnThisDay.days("")(on("FrontPage", LocalDate.of(2026, 3, 5))) ===
        Some(Seq(Day("03", "04", Some("yesterday")), Day("03", "05", Some("today")), Day("03", "06", Some("tomorrow")))))
    }

    "the days around today run across a month's end, by the calendar of today's year" in {
      assert(MacroOnThisDay.days("")(on("FrontPage", LocalDate.of(2026, 3, 1))).map(_.map(d => d.month + "-" + d.day)) ===
        Some(Seq("02-28", "03-01", "03-02")))
      assert(MacroOnThisDay.days("")(on("FrontPage", LocalDate.of(2028, 3, 1))).map(_.map(d => d.month + "-" + d.day)) ===
        Some(Seq("02-29", "03-01", "03-02")))
      assert(MacroOnThisDay.days("")(on("FrontPage", LocalDate.of(2026, 12, 31))).map(_.map(d => d.month + "-" + d.day)) ===
        Some(Seq("12-30", "12-31", "01-01")))
    }

    "[[OnThisDay]] without parentheses reads as an empty argument" in {
      assert(MacroOnThisDay.days(null)(on("--03-01")) === Some(Seq(Day("03", "01"))))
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

    def poster(e: Entry, picture: Option[String] = None, language: Language = Language.Korean) = MacroOnThisDay.toPoster(e, picture, today.getYear, language)(on("FrontPage", today))
    def list(entries: Seq[Entry], dayPages: Seq[String] = Seq(), language: Language = Language.Korean) = MacroOnThisDay.toList(entries, dayPages, language)(on("--12-20", today))

    "a page's name goes to it, its mark to its class, and what the day is to it to the pages that have the property" in {
      val html = list(Seq(film))

      assert(html.contains("""<a href="/w/Some%20Film" rel="nofollow">Some Film</a>"""))
      assert(html.contains("""<a class="schema schema-link schema-movie" href="/w/schema:Movie" title="Movie" aria-label="Movie" rel="nofollow"></a>&nbsp;<a """))
      assert(html.contains("""<a href="/w/schema:datePublished" title=""""))
      assert(html.contains(""">공개</a></span>"""))
      assert(html.contains("""<span class="year"><a href="/w/2017-12-20" rel="nofollow">2017</a></span>"""))
    }

    "a class schema.org does not know has no mark, and a property it does not know is its name, not a link" in {
      val html = list(Seq(Entry(Some("2017-12-20"), Seq("dateOfNothing"), "Some Film", "Nothing")))

      assert(html.contains("""<span class="title"><a href="/w/Some%20Film" rel="nofollow">Some Film</a> <span class="what">dateOfNothing</span></span>"""))
    }

    "an entry without a year leaves its year empty, for the stylesheet's dash, and says nothing of how long ago" in {
      val undated = Entry(None, Seq("birthDate"), "Me", "Person")

      assert(list(Seq(undated)).contains("""<span class="year"></span>"""))
      assert(poster(undated).endsWith(""">출생</a></div></div>"""))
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

    def day(relative: String, entries: Seq[Entry], dayPages: Seq[String] = Seq(), language: Language = Language.Korean, today: LocalDate = today) =
      MacroOnThisDay.toDay(Day("12", "20", Some(relative)), entries, Map(), dayPages, language)(on("FrontPage", today))

    "a day's month and day go to that day's own list; the word beside it, in the reader's language, goes nowhere" in {
      assert(day("yesterday", Seq(film)).startsWith("""<div class="day"><span class="when"><b>어제</b> <a href="/w/--12-20" rel="nofollow">12-20</a></span><div class="posters">"""))
      assert(day("tomorrow", Seq(film), language = Language.English).contains("<b>tomorrow</b>"))
    }

    "the day before and the day after have what today has, and today is told from them" in {
      assert(day("yesterday", Seq(film)) === day("today", Seq(film)).replace("day today", "day").replace("오늘", "어제"))
      assert(day("today", Seq(film)).startsWith("""<div class="day today">"""))
    }

    "how long ago is counted from the day, which across a new year is not in today's" in {
      val lastDay = LocalDate.of(2026, 12, 31)

      assert(day("today", Seq(film), today = lastDay).contains("9년 전"))
      assert(day("tomorrow", Seq(film), today = lastDay).contains("10년 전"))
    }

    "today has the day pages of the years past, and a list has every one it is given" in {
      val dayPages = Seq("2027-12-20", "2026-12-20", "2021-12-20", "2019-12-20")

      assert(day("today", Seq(), dayPages).endsWith("""<div class="dayPages"><span class="label">지난 기록</span> <a href="/w/2021-12-20" rel="nofollow">2021</a> <a href="/w/2019-12-20" rel="nofollow">2019</a></div></div>"""))
      assert("""rel="nofollow">(\d+)</a>""".r.findAllMatchIn(list(Seq(), dayPages)).map(_.group(1)).toSeq === Seq("2027", "2026", "2021", "2019"))
    }

    "a day with nothing on it is not drawn" in {
      assert(day("today", Seq(), Seq("2026-12-20")) === "")
      assert(day("yesterday", Seq()) === "")
      assert(MacroOnThisDay.toCard(Seq("", "", "")) === "")
      assert(list(Seq()) === "")
    }

    "a page's name is text, whatever it is" in {
      val html = poster(Entry(Some("2017-12-20"), Seq("datePublished"), "<b>&\"", "Movie"))

      assert(!html.contains("<b>"))
      assert(html.contains("&lt;b&gt;&amp;"))
    }
  }

  "is registered, so the editor offers it and a page can call it" in {
    assert(ExtractConvertInjectMacro.macroNames.contains("OnThisDay"))
  }
}
