package com.aha00a.logics.wikis.macros

import com.aha00a.tests.provider.EmptyContextWikiPage
import logics.ScreenLanguage.Language
import logics.ScreenLanguage.Text
import logics.wikis.ExtractConvertInjectMacro
import logics.wikis.RenderingMode
import logics.wikis.macros.MacroAroundThisDay
import logics.wikis.macros.MacroAroundThisDay.Day
import logics.wikis.macros.MacroAroundThisDay.DayPage
import logics.wikis.macros.MacroAroundThisDay.Entry
import models.ContextWikiPage
import models.tables.CalculatedLink
import models.tables.CalculatedSchemaOrg
import org.scalatest.freespec.AnyFreeSpec

import java.time.LocalDate

/**
 * The parts of `AroundThisDay` that do not need a database: which days a call is about, how the rows
 * the database returns become a list, and how an entry and a day are drawn. Reading the rows is not
 * covered here. The links are drawn without the page-name set, as the macro draws them, so none is
 * marked missing.
 */
class MacroAroundThisDaySpec extends AnyFreeSpec with EmptyContextWikiPage {
  private def on(name: String, today: LocalDate = LocalDate.of(2026, 10, 24)): ContextWikiPage =
    new ContextWikiPage(Seq(name), RenderingMode.Normal).at(today)

  "which days" - {
    // Which days, by month and day, and the one a card is about.
    def monthDays(argument: String, context: ContextWikiPage) = MacroAroundThisDay.days(argument)(context).map(_.map(d => (if (d.isMain) "*" else "") + d.monthDay))
    def words(argument: String, context: ContextWikiPage, language: Language = Language.Korean) =
      MacroAroundThisDay.days(argument)(context).map(_.map(_.word.map(_(language)).getOrElse("")))
    val march4to6 = Seq(
      Day("03", "04", Some(Text("전날", "The Day Before"))),
      Day("03", "05", isMain = true),
      Day("03", "06", Some(Text("다음 날", "The Day After"))))
    def in(year: String) = march4to6.map(_.copy(year = Some(year)))

    "no argument on a --MM-DD page is that page's day, with the day before and the day after" in {
      assert(MacroAroundThisDay.days("")(on("--03-05")) === Some(march4to6))
    }

    "a day named in the call is the same wherever it stands, and a full date's days have its year" in {
      assert(MacroAroundThisDay.days("--03-05")(on("Anything")) === Some(march4to6))
      assert(MacroAroundThisDay.days("--03-05")(on("--10-24")) === Some(march4to6))
      assert(MacroAroundThisDay.days("--03-05")(on("2020-10-24")) === Some(march4to6))
      assert(MacroAroundThisDay.days("1815-03-05")(on("Anything")) === Some(in("1815")))
    }

    "no argument on a day page is that page's day, not today" in {
      assert(MacroAroundThisDay.days("")(on("2020-03-05")) === Some(in("2020")))
      assert(MacroAroundThisDay.days("2020-03-05")(on("2020-03-05")) === MacroAroundThisDay.days("")(on("2020-03-05")))
    }

    "the days beside a --MM-DD run across the ends of months and years, with February 29th among them" in {
      assert(monthDays("", on("--03-01")) === Some(Seq("02-29", "*03-01", "03-02")))
      assert(monthDays("", on("--02-29")) === Some(Seq("02-28", "*02-29", "03-01")))
      assert(monthDays("", on("--12-31")) === Some(Seq("12-30", "*12-31", "01-01")))
    }

    "those beside a full date are by its own year's calendar" in {
      assert(monthDays("", on("2027-03-01")) === Some(Seq("02-28", "*03-01", "03-02")))
      assert(monthDays("", on("2028-03-01")) === Some(Seq("02-29", "*03-01", "03-02")))
    }

    "a day no month has is by itself, however many days are asked for" in {
      assert(monthDays("", on("--02-30")) === Some(Seq("*02-30")))
      assert(monthDays("2026-02-29, 3", on("Anything")) === Some(Seq("*02-29")))
    }

    "a number is as many days before it and after it, of the page's day or today, or of the day before the comma" in {
      assert(monthDays("3", on("FrontPage")) === Some(Seq("10-21", "10-22", "10-23", "*10-24", "10-25", "10-26", "10-27")))
      assert(monthDays("2", on("--03-01")) === Some(Seq("02-28", "02-29", "*03-01", "03-02", "03-03")))
      assert(monthDays("2", on("2026-03-01")) === Some(Seq("02-27", "02-28", "*03-01", "03-02", "03-03")))
      assert(monthDays("--10-23, 2", on("Anything")) === Some(Seq("10-21", "10-22", "*10-23", "10-24", "10-25")))
      assert(monthDays(" --10-23,2 ", on("Anything")) === monthDays("--10-23, 2", on("Anything")))
      assert(MacroAroundThisDay.days("1")(on("--03-05")) === Some(march4to6))
    }

    "0 is the day by itself" in {
      assert(MacroAroundThisDay.days("0")(on("2020-01-04")) === Some(Seq(Day("01", "04", isMain = true, year = Some("2020")))))
      assert(monthDays("0", on("FrontPage")) === Some(Seq("*10-24")))
      assert(monthDays("--10-23, 0", on("Anything")) === Some(Seq("*10-23")))
    }

    "7 is the most, and a larger number is taken for it" in {
      assert(monthDays("7", on("FrontPage")).map(days => (days.size, days.head, days.last)) === Some((15, "10-17", "10-31")))
      for (many <- Seq("8", "365", "99999999999999999999"))
        assert(monthDays(many, on("FrontPage")) === monthDays("7", on("FrontPage")))
    }

    "each day has its word: from today, and from any other day" in {
      assert(words("4", on("FrontPage")) === Some(Seq("4일 전", "3일 전", "그저께", "어제", "오늘", "내일", "모레", "3일 뒤", "4일 뒤")))
      assert(words("3", on("FrontPage"), Language.English) ===
        Some(Seq("3 Days Ago", "The Day Before Yesterday", "Yesterday", "Today", "Tomorrow", "The Day After Tomorrow", "In 3 Days")))
      assert(words("3", on("--03-05")) === Some(Seq("3일 전", "2일 전", "전날", "", "다음 날", "2일 뒤", "3일 뒤")))
      assert(words("2", on("--03-05"), Language.English) === Some(Seq("2 Days Before", "The Day Before", "", "The Day After", "2 Days After")))
    }

    "no argument on any other page is today, with the day before and the day after, zero-padded" in {
      assert(MacroAroundThisDay.days("")(on("FrontPage", LocalDate.of(2026, 3, 5))) === Some(Seq(
        Day("03", "04", Some(Text("어제", "Yesterday")), year = Some("2026")),
        Day("03", "05", Some(Text("오늘", "Today")), isMain = true, year = Some("2026")),
        Day("03", "06", Some(Text("내일", "Tomorrow")), year = Some("2026")))))
    }

    "each day has the year it is in, which at a year's end is not today's; a day without a year has none" in {
      def years(argument: String, context: ContextWikiPage) = MacroAroundThisDay.days(argument)(context).map(_.map(_.year.getOrElse("")))
      assert(years("", on("FrontPage", LocalDate.of(2026, 12, 31))) === Some(Seq("2026", "2026", "2027")))
      assert(years("", on("2027-01-01")) === Some(Seq("2026", "2027", "2027")))
      assert(years("", on("--12-31")) === Some(Seq("", "", "")))
      assert(years("2026-02-29, 3", on("Anything")) === Some(Seq("2026")))
    }

    "the days around today run across a month's end, by the calendar of today's year" in {
      assert(monthDays("", on("FrontPage", LocalDate.of(2026, 3, 1))) === Some(Seq("02-28", "*03-01", "03-02")))
      assert(monthDays("", on("FrontPage", LocalDate.of(2028, 3, 1))) === Some(Seq("02-29", "*03-01", "03-02")))
      assert(monthDays("", on("FrontPage", LocalDate.of(2026, 12, 31))) === Some(Seq("12-30", "*12-31", "01-01")))
    }

    "[[AroundThisDay]] without parentheses reads as an empty argument" in {
      assert(MacroAroundThisDay.days(null)(on("--03-01")) === MacroAroundThisDay.days("")(on("--03-01")))
    }

    "an impossible month or day is not a day" in {
      assert(MacroAroundThisDay.days("--13-01")(on("Anything")) === None)
      assert(MacroAroundThisDay.days("--10-32")(on("Anything")) === None)
      assert(MacroAroundThisDay.days("October 23")(on("Anything")) === None)
    }

    "nor is anything else that is not a day, a number of days, or the two with a comma between" in {
      for (argument <- Seq("-1", "1.5", "+1", "three", ",", ", 3", "--10-23,", "3, --10-23", "--10-23, -1", "--10-23, 3, 4", "--10-23, --10-25", "--10-23 3"))
        assert(MacroAroundThisDay.days(argument)(on("Anything")) === None, argument)
    }

    "a bad argument is an argument error rather than today" in {
      val html = MacroAroundThisDay.toHtmlString("not-a-day")(on("Anything"))

      assert(html === """<div class="error">Argument Error - [[AroundThisDay(not-a-day)]]</div>""")
    }
  }

  "entries" - {
    def row(page: String, prop: String, value: String, cls: String = "Person") = CalculatedSchemaOrg(page, cls, prop, value)

    "run newest first, with the year-less ones after the dated ones" in {
      val entries = MacroAroundThisDay.toEntries(Seq(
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
      val entries = MacroAroundThisDay.toEntries(Seq(
        row("Ada", "birthDate", "1815-10-23", cls = "Thing"),
        row("Ada", "birthDate", "1815-10-23", cls = "Person"),
      ))

      assert(entries === Seq(Entry(Some("1815-10-23"), Seq("birthDate"), "Ada", "Person")))
    }

    "have a page once a date, whatever number of properties hold it, in the order they come about" in {
      val entries = MacroAroundThisDay.toEntries(Seq("endDate", "datePublished", "dateOfNothing", "startDate")
        .map(row("Series", _, "2020-10-23", cls = "TVSeries")))

      assert(entries === Seq(Entry(Some("2020-10-23"), Seq("startDate", "datePublished", "endDate", "dateOfNothing"), "Series", "TVSeries")))
    }

    "have a page twice that has the day in two years" in {
      val entries = MacroAroundThisDay.toEntries(Seq(row("Ada", "birthDate", "1815-10-23"), row("Ada", "deathDate", "1852-10-23")))

      assert(entries.map(e => e.date -> e.props) === Seq(Some("1852-10-23") -> Seq("deathDate"), Some("1815-10-23") -> Seq("birthDate")))
    }

    "ignore a property that is not a date, as the Schema renderer does, and a value that is none" in {
      assert(MacroAroundThisDay.toEntries(Seq(row("Ada", "description", "1815-10-23"), row("Ada", "birthDate", "18ab-10-23"))).isEmpty)
    }
  }

  "drawn" - {
    val film = Entry(Some("2017-12-20"), Seq("datePublished"), "Some Film", "Movie")
    val today = LocalDate.of(2026, 12, 20)

    def poster(e: Entry, picture: Option[String] = None, language: Language = Language.Korean) =
      MacroAroundThisDay.toPoster(e, picture, language)(on("FrontPage", today))
    def dayPoster(page: DayPage) =
      MacroAroundThisDay.toPoster(page)(on("FrontPage", today))
    def posters(entries: Seq[Entry], dayPages: Seq[DayPage] = Seq()) =
      MacroAroundThisDay.toPosters(entries, dayPages, _ => None, Language.Korean)(on("FrontPage", today))

    "a page's name goes to it, and what the day is to it to the pages that have the property" in {
      val html = poster(film)

      assert(html.contains("""<div class="name"><a href="/w/Some%20Film" rel="nofollow">Some Film</a></div>"""))
      assert(html.contains("""<div class="what"><a href="/w/schema:datePublished" title=""""))
      assert(html.endsWith(""">공개</a></div></div>"""))
      assert(poster(film.copy(props = Seq("startDate", "datePublished"))).contains(""">시작</a>·<a """))
      assert(poster(film, language = Language.English).contains(""">published</a></div>"""))
    }

    "a shop went out of business on the day a company was dissolved on" in {
      val gone = Entry(Some("2024-12-30"), Seq("dissolutionDate"), "Some Place", "Restaurant")

      assert(poster(gone).endsWith(""">폐업</a></div></div>"""))
      assert(poster(gone, language = Language.English).endsWith(""">out of business</a></div></div>"""))
      assert(poster(gone).contains("""<div class="what"><a href="/w/schema:dissolutionDate" title=""""))
      assert(poster(gone.copy(cls = "LocalBusiness")).endsWith(""">폐업</a></div></div>"""))
      assert(poster(gone.copy(cls = "Corporation")).endsWith(""">해산</a></div></div>"""))
      assert(poster(gone.copy(cls = "MusicGroup"), language = Language.English).endsWith(""">dissolved</a></div></div>"""))
      assert(poster(gone.copy(props = Seq("foundingDate", "dissolutionDate"))).contains(""">설립</a>·<a """))
    }

    "a property schema.org does not know is its name, not a link" in {
      assert(poster(film.copy(props = Seq("dateOfNothing"))).endsWith("""<div class="what">dateOfNothing</div></div>"""))
    }

    "an entry whose date has no year says nothing of when" in {
      val html = poster(Entry(None, Seq("birthDate"), "Me", "Person"))
      assert(html.contains("""Me</a></div><div class="what">""") && html.endsWith(""">출생</a></div></div>"""))
    }

    "the date is whole, on a line between the name and the words, and goes to its page; a day page's is its name, and is not said again under it" in {
      assert(poster(film).contains("""Some Film</a></div><div class="date"><a href="/w/2017-12-20" rel="nofollow">2017-12-20</a></div><div class="what">"""))
      assert(dayPoster(DayPage("2017-12-20", "", None)).endsWith("""<div class="name"><a href="/w/2017-12-20" rel="nofollow">2017-12-20</a></div></div>"""))
    }

    "a picture takes itself out when it does not come, and leaves the mark that is there without one" in {
      val without = """<a class="picture schema-link schema-movie" href="/w/Some%20Film" rel="nofollow" tabindex="-1" aria-hidden="true"></a>"""

      assert(poster(film).contains(without))
      assert(poster(film, Some("https://pictures.test/a.png?b=1&c=\"")).contains(without.replace("></a>",
        """><img src="https://pictures.test/a.png?b=1&amp;c=&quot;" alt="" loading="lazy" onerror="this.remove()"/></a>""")))
    }

    "a day page's words are in the picture's place when it has none, and under the rest when it has" in {
      val name = """<div class="name"><a href="/w/2017-12-20" rel="nofollow">2017-12-20</a></div>"""

      assert(dayPoster(DayPage("2017-12-20", "비 <b>가", None)) ===
        s"""<div class="poster dayPage"><a class="picture" href="/w/2017-12-20" rel="nofollow" tabindex="-1"><span class="words">비 &lt;b&gt;가</span></a>$name</div>""")
      val pictured = dayPoster(DayPage("2017-12-20", "비 <b>가", Some("https://pictures.test/a.png")))
      assert(pictured.contains("""<a class="picture" href="/w/2017-12-20" rel="nofollow" tabindex="-1" aria-hidden="true"><img src="https://pictures.test/a.png" """))
      assert(pictured.endsWith(s"""$name<div class="words">비 &lt;b&gt;가</div></div>"""))
      assert(dayPoster(DayPage("2017-12-20", "", None)).contains("""aria-hidden="true"></a>"""))
    }

    "a day's month and day go to that day's own list; its year before them and the word beside it, in the reader's language, go nowhere" in {
      def day(word: Option[Text], isMain: Boolean = false, language: Language = Language.Korean, year: Option[String] = None) =
        MacroAroundThisDay.toDay(Day("12", "20", word, isMain, year), "(posters)", language)(on("FrontPage", today))

      assert(day(Some(Text("어제", "Yesterday"))) === """<div class="day"><span class="when"><b>어제</b> <a href="/w/--12-20" rel="nofollow">12-20</a></span>(posters)</div>""")
      assert(day(Some(Text("어제", "Yesterday")), language = Language.English).contains("<b>Yesterday</b> "))
      assert(day(Some(Text("어제", "Yesterday")), year = Some("2026")).contains("""<b>어제</b> 2026-<a href="/w/--12-20" rel="nofollow">12-20</a></span>"""))
      assert(day(None, isMain = true) === """<div class="day main"><span class="when"><a href="/w/--12-20" rel="nofollow">12-20</a></span>(posters)</div>""")
      assert(day(None, isMain = true, year = Some("2026")).contains("""<span class="when">2026-<a href="/w/--12-20" rel="nofollow">12-20</a></span>"""))
    }

    "a day with nothing on it is not drawn, and no card when there is none" in {
      assert(posters(Seq()) === "")
      assert(MacroAroundThisDay.toDay(Day("12", "20", isMain = true), "", Language.Korean)(on("FrontPage", today)) === "")
      assert(MacroAroundThisDay.toCard(Seq("", "", "")) === "")
    }

    "the newest is first, day page or not; on one date the day page is last, and what has no year is at the end" in {
      val undated = Entry(None, Seq("birthDate"), "Somebody", "Person")
      val names = """<div class="name"><a [^>]*>([^<]+)</a>""".r.findAllMatchIn(posters(Seq(film, undated), Seq("2021-12-20", "2017-12-20", "2009-12-20").map(DayPage(_, "", None)))).map(_.group(1)).toSeq
      assert(names === Seq("2021-12-20", "Some Film", "2017-12-20", "2009-12-20", "Somebody"))
    }

    "a day page borrows no picture that is on its day already, with a page or with another day page" in {
      def drawn(entries: Seq[Entry], dayPages: DayPage*) = {
        val html = MacroAroundThisDay.toPosters(entries, dayPages, Map("Some Film" -> "film.png").get, Language.Korean)(on("FrontPage", today))
        """<div class="poster[ "].*?(?=<div class="poster[ "]|$)""".r.findAllIn(html).map(p =>
          """<div class="name"><a [^>]*>([^<]+)<""".r.findFirstMatchIn(p).get.group(1) -> """<img src="([^"]*)"""".r.findFirstMatchIn(p).map(_.group(1)).getOrElse("")).toSeq
      }
      def dayPage(year: Int, own: Option[String], lent: String*) = DayPage(s"$year-12-20", "words", own, lent)

      // The page written on the day it is about, and that day's page.
      assert(drawn(Seq(film), dayPage(2017, None, "film.png")) === Seq("Some Film" -> "film.png", "2017-12-20" -> ""))
      assert(drawn(Seq(film), dayPage(2017, None, "film.png", "food.png")) === Seq("Some Film" -> "film.png", "2017-12-20" -> "food.png"))
      // Between day pages the newest has it, in whatever order they come.
      assert(drawn(Seq(), dayPage(2016, None, "food.png"), dayPage(2021, None, "food.png"), dayPage(2019, None, "food.png", "film.png")) ===
        Seq("2021-12-20" -> "food.png", "2019-12-20" -> "film.png", "2016-12-20" -> ""))
      // One of its own is not borrowed, so it stays, and no other day page takes it first.
      assert(drawn(Seq(film), dayPage(2021, None, "own.png"), dayPage(2016, Some("own.png")), dayPage(2015, Some("film.png"))) ===
        Seq("2021-12-20" -> "", "Some Film" -> "film.png", "2016-12-20" -> "own.png", "2015-12-20" -> "film.png"))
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
    def read(description: String, links: Seq[CalculatedLink] = Seq(), date: String = "2019-12-20") = MacroAroundThisDay.toDayPage(date, description, links, pictures.get)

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

    "may borrow the pictures of the pages it speaks of, the first of them first, by the words its links are drawn with" in {
      val links = Seq(link("Attached"), link("Film", "그 영화"), link("Later"), link("No Picture", "비가"))

      assert(read("2019-12-20 금 비가 오다. 그 영화 보다. Later 읽다.", links).lent === Seq("film.png", "later.png", "a.png"))
      assert(read("2019-12-20 금 Later 읽다. 그 영화 보다.", links).lent === Seq("later.png", "film.png", "a.png"))
      assert(read("2019-12-20 금 비가 오다.", links).lent.head === "a.png")
      assert(read("2019-12-20 금 비가 오다.", Seq(link("No Picture"))) === DayPage("2019-12-20", "비가 오다.", None))
    }

    "has its own picture before any other's" in {
      val page = read("", Seq(link("Film")), "2017-12-20")

      assert(page.picture === Some("own.png"))
      assert(MacroAroundThisDay.lend(Seq(page), Seq()).map(_.picture) === Seq(Some("own.png")))
    }
  }

  "is registered, so the editor offers it and a page can call it" in {
    assert(ExtractConvertInjectMacro.macroNames.contains("AroundThisDay"))
  }
}
