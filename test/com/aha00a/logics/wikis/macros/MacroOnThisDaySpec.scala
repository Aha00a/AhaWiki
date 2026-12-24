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
        Entry(Some("1815-10-23"), "birthDate", "Ada"),
        Entry(Some("1815-10-23"), "birthDate", "Bee"),
        Entry(Some("1066-10-23"), "deathDate", "Old"),
        Entry(None, "birthDate", "Me"),
      ))
    }

    "list a page once per property, not once per class" in {
      val entries = MacroOnThisDay.toEntries(Seq(
        row("Ada", "birthDate", "1815-10-23", cls = "Person"),
        row("Ada", "birthDate", "1815-10-23", cls = "Thing"),
      ))

      assert(entries === Seq(Entry(Some("1815-10-23"), "birthDate", "Ada")))
    }

    "keep a page that has two dates on this day under both" in {
      val entries = MacroOnThisDay.toEntries(Seq(
        row("Festival", "startDate", "2020-10-23", cls = "Event"),
        row("Festival", "endDate", "2020-10-23", cls = "Event"),
      ))

      assert(entries.map(_.prop) === Seq("endDate", "startDate"))
    }

    "ignore a property that is not a date, as the Schema renderer does" in {
      val entries = MacroOnThisDay.toEntries(Seq(row("Ada", "description", "1815-10-23")))

      assert(entries.isEmpty)
    }
  }

  "drawn" - {
    "an entry links its date to the day's page and its property to the pages that have it, and keeps the property's name" in {
      val html = MacroOnThisDay.toListItem(Entry(Some("2017-12-20"), "datePublished", "Some Film"))(on("FrontPage"))

      assert(html.contains("""<span class="date"><a href="/w/2017-12-20" rel="nofollow">2017-12-20</a></span>"""))
      assert(html.contains("""<a href="/w/schema:datePublished" title=""""))
      assert(html.contains(""">datePublished</a></span>"""))
      assert(html.contains("""<a href="/w/Some%20Film" rel="nofollow">Some Film</a>"""))
    }

    "an entry without a year leaves its date empty, for the stylesheet's dash" in {
      val html = MacroOnThisDay.toListItem(Entry(None, "birthDate", "Me"))(on("FrontPage"))

      assert(html.contains("""<span class="date"></span>"""))
    }

    "a property schema.org does not know is its name, not a link" in {
      val html = MacroOnThisDay.toListItem(Entry(Some("2017-12-20"), "dateOfNothing", "Some Film"))(on("FrontPage"))

      assert(html.contains("""<span class="prop">dateOfNothing</span>"""))
    }

    "a day's month and day go to that day's own list; the word beside it goes nowhere" in {
      val html = MacroOnThisDay.toDay(Day("12", "20", Some("today")), Seq(Entry(Some("2017-12-20"), "datePublished", "Some Film")), Language.English)(on("FrontPage"))

      assert(html.contains("""<span class="monthDay"><a href="/w/--12-20" rel="nofollow">12-20</a></span> <span class="relative">today</span>"""))
    }

    "the word beside it is in the reader's language; the day's class stays English for the stylesheet" in {
      val entries = Seq(Entry(Some("2017-12-20"), "datePublished", "Some Film"))
      val words = Seq("yesterday", "today", "tomorrow").map { w =>
        val html = MacroOnThisDay.toDay(Day("12", "20", Some(w)), entries, Language.Korean)(on("FrontPage"))
        assert(html.startsWith(s"""<div class="OnThisDayDay $w">"""))
        """<span class="relative">([^<]*)</span>""".r.findFirstMatchIn(html).map(_.group(1)).getOrElse("")
      }

      assert(words === Seq("어제", "오늘", "내일"))
    }

    "the date of the page it is on is bold, not a link" in {
      val html = MacroOnThisDay.toListItem(Entry(Some("2017-12-20"), "datePublished", "Some Film"))(on("2017-12-20"))

      assert(html.contains("""<span class="date"><b>2017-12-20</b></span>"""))
    }
  }

  "is registered, so the editor offers it and a page can call it" in {
    assert(ExtractConvertInjectMacro.macroNames.contains("OnThisDay"))
  }
}
