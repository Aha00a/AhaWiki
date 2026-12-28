package com.aha00a.logics.wikis

import logics.wikis.OpeningHours
import logics.wikis.OpeningHours.Line
import logics.wikis.OpeningHours.Rule
import org.scalatest.freespec.AnyFreeSpec

/**
 * How `openingHours` is read (`OpeningHours`): schema.org's form, a value at a time, and the lines
 * a page and a #!Query draw from them. The values are those aha00a.com's restaurant pages and the
 * Restaurants sheet hold, written in that form.
 */
class OpeningHoursSpec extends AnyFreeSpec {
  private def shown(values: String*): Seq[String] = OpeningHours.lines(values).map(OpeningHours.text)

  "a value of days and hours" - {
    "reads its days as ISO counts them, Monday 1, and its hours in minutes" in {
      assert(OpeningHours.parse("Mo-Sa 17:00-24:00") === Some(Rule(1 to 6, Seq(1020 -> 1440))))
    }
    "takes several hours, with or without a space after the comma" in {
      assert(OpeningHours.parse("Mo-Fr 08:00-12:00,13:00-17:30") === Some(Rule(1 to 5, Seq(480 -> 720, 780 -> 1050))))
      assert(OpeningHours.parse("Mo-Fr 08:00-12:00, 13:00-17:30") === OpeningHours.parse("Mo-Fr 08:00-12:00,13:00-17:30"))
    }
    "takes days one by one and in runs" in {
      assert(OpeningHours.parse("Mo,Tu,Th-Su 15:00-23:00").map(_.days) === Some(Seq(1, 2, 4, 5, 6, 7)))
    }
    "takes a run round the end of the week" in {
      assert(OpeningHours.parse("Fr-Mo 18:00-02:00").map(_.days) === Some(Seq(1, 5, 6, 7)))
    }
    "keeps hours that close the next day as written" in {
      assert(OpeningHours.parse("Mo-Su 17:00-02:00") === Some(Rule(1 to 7, Seq(1020 -> 120))))
    }
  }

  "a value of days alone is open all day on them, and one of hours alone on every day" in {
    assert(OpeningHours.parse("Mo-Su") === Some(Rule(1 to 7, Seq.empty)))
    assert(OpeningHours.parse("17:00-22:00") === Some(Rule(1 to 7, Seq(1020 -> 1320))))
  }

  "what the restaurant pages wrote before is not read" in {
    Seq("T17:00/T24:00", "일요일 휴무", "월요일", "W-1", "09:00-21:30 LO", "Mo-Sa 25:00-26:00", "mo-sa 10:00-20:00", "")
      .foreach(v => withClue(v)(assert(OpeningHours.parse(v) === None)))
  }

  "the days are named in the site's language, Monday first" in {
    assert(OpeningHours.weekdays.map(_._1) === Seq("월", "화", "수", "목", "금", "토", "일"))
  }

  "the lines" - {
    "name a run of three days or more by its ends" in {
      assert(shown("Mo-Sa 17:00-24:00") === Seq("월–토 17:00–24:00"))
      assert(shown("Mo-Su 10:00-21:00") === Seq("월–일 10:00–21:00"))
    }
    "name shorter runs day by day" in {
      assert(shown("Sa,Su 12:00-23:00") === Seq("토·일 12:00–23:00"))
      assert(shown("Mo,Tu,Th-Su 15:00-23:00") === Seq("월·화·목–일 15:00–23:00"))
    }
    "put the values of the same days on one line, earliest hours first" in {
      assert(shown("Tu-Su 17:00-20:30", "Tu-Su 12:00-15:30") === Seq("화–일 12:00–15:30, 17:00–20:30"))
      assert(OpeningHours.lines(Seq("Tu-Su 17:00-20:30", "Tu-Su 12:00-15:30")) ===
        Seq(Right(Line("화–일", Seq("Tu-Su 12:00-15:30" -> Seq("12:00–15:30"), "Tu-Su 17:00-20:30" -> Seq("17:00–20:30"))))))
    }
    "keep each part whole in HTML: the days and each hours, a line breaking only between them" in {
      assert(OpeningHours.lines(Seq("Mo-Fr 08:00-12:00,13:00-17:30")).map(OpeningHours.html) === Seq(
        """<span class="openingHoursPart">월–금</span> <span class="openingHoursPart">08:00–12:00,</span> <span class="openingHoursPart">13:00–17:30</span>"""))
      // The comma goes with the hours before it: a comma of its own was a line of its own.
      assert(OpeningHours.lines(Seq("Tu-Su 17:00-20:30", "Tu-Su 12:00-15:30")).collect { case Right(line) => OpeningHours.drawn(line) } ===
        Seq(Seq("Tu-Su 12:00-15:30" -> Seq("12:00–15:30,"), "Tu-Su 17:00-20:30" -> Seq("17:00–20:30"))))
      assert(OpeningHours.lines(Seq("<b>irregular</b>")).map(OpeningHours.html) === Seq("&lt;b&gt;irregular&lt;/b&gt;"))
    }
    "come Monday's first" in {
      assert(shown("Sa,Su 12:00-23:00", "Mo-Fr 17:00-23:00") === Seq("월–금 17:00–23:00", "토·일 12:00–23:00"))
    }
    "give days alone with no hours" in {
      assert(shown("Fr,Sa") === Seq("금·토"))
    }
    "give a value that does not read as written, after the rest" in {
      assert(shown("연중무휴", "Mo-Su 10:00-21:00") === Seq("월–일 10:00–21:00", "연중무휴"))
    }
  }

  "the days open are those any value that reads says" in {
    assert(OpeningHours.openDays(Seq("Mo-Fr 17:00-23:00", "Sa 12:00-23:00", "둘째 일요일 휴무")) === Seq(1, 2, 3, 4, 5, 6))
    assert(OpeningHours.openDays(Seq("T17:00/T24:00")) === Seq.empty)
  }

  // The Restaurants sheet's own, as its 75 cells were on 2026-12-26.
  "a sheet's shorthand" - {
    val week = 1 to 7
    val weekdays = 1 to 5
    def hours(times: (Double, Double)*): Seq[(Int, Int)] = times.map { case (from, to) => (from * 60).toInt -> (to * 60).toInt }

    "is days, then the hours on them, in the ways they are written" in {
      for (text <- Seq("월화수목금토일 17~24", "월화수목금토일17~24", "월화수목금토일: 17~24", "목금토일월화수 17 ~ 24", "월~일 17-24", "매일 17:00–24:00", "연중무휴 17.00~24"))
        assert(OpeningHours.shorthand(text) === Seq(Rule(week, hours(17.0 -> 24.0))), text)
      assert(OpeningHours.shorthand("평일 11~14, 주말 12~20") === Seq(Rule(weekdays, hours(11.0 -> 14.0)), Rule(Seq(6, 7), hours(12.0 -> 20.0))))
      assert(OpeningHours.shorthand("금~월 11~14") === Seq(Rule(Seq(1, 5, 6, 7), hours(11.0 -> 14.0))))
    }

    "has half hours, breaks and days that differ" in {
      assert(OpeningHours.shorthand("월화수목금 17~19, 19.5~21.5, 토일 13~15, 17~19") ===
        Seq(Rule(weekdays, hours(17.0 -> 19.0, 19.5 -> 21.5)), Rule(Seq(6, 7), hours(13.0 -> 15.0, 17.0 -> 19.0))))
      assert(OpeningHours.shorthand("월화수목금11.5~26 토17.5~23") === Seq(Rule(weekdays, hours(11.5 -> 26.0)), Rule(Seq(6), hours(17.5 -> 23.0))))
    }

    "says nothing of what it only half says" in {
      for (text <- Seq("", "금토", "17~24", "비정기적.. 전화必", "월 9", "월화 9~32", "월화 25~26", "2026-12-26", "010-1234-5678"))
        assert(OpeningHours.shorthand(text) === Seq.empty, text)
    }

    "ends at a day off, and takes a last order for what it is" in {
      assert(OpeningHours.shorthand("월화수목금 18~24, 토일: 15~24, 둘째셋째일요일 휴무") === Seq(Rule(weekdays, hours(18.0 -> 24.0)), Rule(Seq(6, 7), hours(15.0 -> 24.0))))
      assert(OpeningHours.shorthand("월화수목금토일 11.5~15.5, 17~21.5 LO14.5,20.5") === Seq(Rule(week, hours(11.5 -> 15.5, 17.0 -> 21.5))))
      assert(OpeningHours.shorthand("월화수목금토일 11~23(LO22)") === Seq(Rule(week, hours(11.0 -> 23.0))))
    }
  }

  // No sheet had a way to say it until 2026-12-28, when the owner asked for the places that are gone to be marked.
  "a sheet says a place has gone out of business by beginning its hours so, and by nothing else" in {
    for (gone <- Seq("폐업", "폐업 2023-05", " 폐점(2022)", "Out of business", "permanently closed since 2021")) assert(OpeningHours.defunct(gone), gone)
    for (open <- Seq("", "월화수목금 11~21", "일요일 휴무", "매일 17~26", "화수목 12~15 폐업 준비", "폐업신고", "out of businesses", "비정기적, 전화")) assert(!OpeningHours.defunct(open), open)
    // `closed` said it too on its first day, 2026-12-28. Among hours the word is a day of rest, as the owner said of it.
    for (resting <- Seq("Closed", "Closed Sundays", "closed since 2021", "closedown sale")) assert(!OpeningHours.defunct(resting), resting)
    assert(OpeningHours.shorthand("폐업 2023-05") === Seq.empty, "and such a text has no hours")
  }

  "when the rules have a place open: a day, and from when to when on it, past midnight too" in {
    assert(OpeningHours.spans(Seq(Rule(Seq(5, 6), Seq(1020 -> 120)))) === Seq((5, 1020, 1560), (6, 1020, 1560)))
    assert(OpeningHours.spans(Seq(Rule(Seq(1), Seq(1020 -> 1560)))) === Seq((1, 1020, 1560)))
    assert(OpeningHours.spans(Seq(Rule(Seq(7), Seq.empty))) === Seq((7, 0, 1440)))
    assert(OpeningHours.spans(Seq.empty) === Seq.empty)
  }
}
