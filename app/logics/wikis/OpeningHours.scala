package logics.wikis

import com.aha00a.commons.Implicits._
import logics.AhaWikiConfig
import logics.wikis.RenderLimit.LimitedPattern

import java.time.DayOfWeek
import java.time.format.TextStyle
import java.util.Locale

/**
 * A place's `openingHours`, read as schema.org writes it: the days, then the hours on them.
 *
 *   openingHours	Tu-Su 12:00-15:30	Tu-Su 17:00-20:30
 *
 * Days are `Mo` `Tu` `We` `Th` `Fr` `Sa` `Su`, a run of them with `-` and several with `,`; hours
 * are `HH:MM-HH:MM`, several with `,`. A value of days alone is open all day on them, and one of
 * hours alone is open on every day. Hours that close earlier than they open close the next day
 * (`Mo-Sa 18:00-02:00`), as Google reads them.
 *
 * Since 2026-12-23. Until then the property was words the engine did not read -- aha00a.com's
 * restaurant pages wrote `T17:00/T24:00`, `일요일 휴무` and each open day, or `W-1`…`W-6` -- so a
 * #!Query listed them as page links in the order of the alphabet, and the JSON-LD handed them to
 * search engines as they were. The owner chose schema.org's own form over Korean shorthand the
 * engine would have to define (`월화수목금토 17~24`, which the Restaurants sheet uses) and over
 * `openingHoursSpecification` blocks, a block for every hours: the stored text is then what
 * schema.org says it is, and the JSON-LD needs no converting. A sheet's own column stays in the
 * shorthand, and since 2026-12-26 `shorthand` reads it, for a #!Map to say which places are open now.
 *
 * What the form cannot say -- a last order, a day off on the second and third Sunday, «irregular,
 * call first» -- is written elsewhere on the page. A value that does not read is shown as written.
 */
object OpeningHours {
  val Key = "openingHours"

  private val Codes: Seq[String] = Seq("Mo", "Tu", "We", "Th", "Fr", "Sa", "Su")
  private val Day = Codes.mkString("(?:", "|", ")")
  private val DayItem = s"""$Day(?:-$Day)?"""
  private val Days = s"""$DayItem(?:,$DayItem)*""".limited
  private val Time = """(?:(?:[01]?\d|2[0-3]):[0-5]\d|24:00)"""
  private val Hours = s"""($Time)-($Time)""".limited
  private val HoursList = s"""$Time-$Time(?:\\s*,\\s*$Time-$Time)*""".limited

  /** One value: its days (1 is Monday, 7 Sunday, as ISO counts them) and its hours on them, in minutes from midnight; none is all day. */
  case class Rule(days: Seq[Int], hours: Seq[(Int, Int)])

  def parse(value: String): Option[Rule] = {
    // `Fr-Mo` goes round the end of the week.
    def days(text: String): Seq[Int] = text.split(",").toSeq.flatMap { item =>
      item.split("-").map(code => Codes.indexOf(code) + 1) match {
        case Array(from, to) => (0 to (to - from + 7) % 7).map(step => (from - 1 + step) % 7 + 1)
        case Array(only) => Seq(only)
      }
    }.distinct.sorted
    def minutes(time: String): Int = time.split(":") match { case Array(h, m) => h.toInt * 60 + m.toInt }
    def hours(text: String): Seq[(Int, Int)] =
      Hours.findAllMatchIn(text).map(m => minutes(m.group(1)) -> minutes(m.group(2))).toSeq.sortBy(_._1)
    val trimmed = value.trim
    trimmed.split("""\s+""", 2).toSeq match {
      case Seq(d @ Days(), h @ HoursList()) => Some(Rule(days(d), hours(h)))
      case Seq(d @ Days()) => Some(Rule(days(d), Seq.empty))
      case _ if HoursList.matches(trimmed) => Some(Rule(1 to 7, hours(trimmed)))
      case _ => None
    }
  }

  private val ShortDays = "월화수목금토일"
  private val DaysTogether = Map("매일" -> (1 to 7), "연중무휴" -> (1 to 7), "평일" -> (1 to 5), "주말" -> (6 to 7))
  // A run of the days' letters that is a word of its own: not the ones in `둘째셋째일요일`.
  private val ShortDay = s"""(?<![가-힣])[$ShortDays]+(?:\\s*[~–-]\\s*[$ShortDays])?(?![가-힣])"""
  private val ShortTime = """(?<!\d|\d[.:])(\d{1,2})([.:][0-5]\d|\.5)?(?!\d|[.:]\d)"""
  private val Shorthand = s"""($ShortDay)|$ShortTime\\s*[~–-]\\s*$ShortTime|([가-힣]+)""".limited

  /**
   * The hours a `#!Map` table's `영업시간` says, as people write them in a sheet: the days, then the hours
   * on them, as often as they differ -- `월화수목금 11.5~15, 17~21 토일 12~23`. The days are the week's letters
   * in any order, `월~금`, or `매일`, `평일`, `주말`; an hour is `17`, `11.5` or `11:30`, and one past 24 is the
   * next day's (`17~26`).
   *
   * Only what says both: days with no hours, hours with no days and everything else is left out, so
   * that a place is said to be open only when its text says so. `일요일 휴무` ends what the days before
   * it are for.
   */
  def shorthand(text: String): Seq[Rule] = {
    def minutes(hour: String, rest: String): Int = hour.toInt * 60 + (rest match {
      case null => 0
      case ".5" => 30
      case clock => clock.drop(1).toInt
    })
    def days(word: String): Seq[Int] = {
      val named = word.filter(c => ShortDays.contains(c)).map(c => ShortDays.indexOf(c.toInt) + 1)
      if (word.exists("~–-".contains(_))) named.init ++ (0 to (named.last - named(named.size - 2) + 7) % 7).map(step => (named(named.size - 2) - 1 + step) % 7 + 1)
      else named
    }.distinct.sorted
    val (rules, _) = Shorthand.findAllMatchIn(text).foldLeft((Seq.empty[Rule], Seq.empty[Int])) { case ((read, on), m) =>
      if (m.group(1) != null) (read, days(m.group(1)))
      else if (m.group(6) != null) (read, DaysTogether.getOrElse(m.group(6), if (m.group(6).contains("휴")) Seq.empty else on))
      else {
        val (from, to) = (minutes(m.group(2), m.group(3)), minutes(m.group(4), m.group(5)))
        if (on.isEmpty || from >= Day24 || to > Day24 + Morning) (read, on)
        else read.lastOption match {
          case Some(Rule(`on`, hours)) => (read.init :+ Rule(on, hours :+ (from -> to)), on)
          case _ => (read :+ Rule(on, Seq(from -> to)), on)
        }
      }
    }
    rules
  }

  private val Defunct = """(?i)^\s*(?:폐업|폐점|out of business|permanently closed)(?![a-z가-힣])""".limited

  /**
   * Whether a `#!Map` table's `영업시간` says the place has gone out of business: it begins with `폐업`, `폐점`,
   * `out of business` or `permanently closed`, and may go on to say since when (`폐업 2023-05`). No sheet
   * had a way to say it until 2026-12-28, and of the owner's 132 restaurants with visits 79 were last
   * gone to in 2020 or before. A day it is closed on (`일요일 휴무`) is another thing, and so is a word that
   * only begins so.
   *
   * `closed` alone said it too on that first day, and it was a fault: a cell that begins `Closed Sundays`
   * says when the place rests, which is what the word means among hours. So the owner said of the word,
   * which this was named by until then.
   */
  def defunct(text: String): Boolean = Defunct.findFirstIn(text).isDefined

  private val Day24 = 24 * 60
  /** How far into the next day a shorthand's hours may go: `19~28` is until four in the morning, and 9~32 no hours. */
  private val Morning = 6 * 60

  /**
   * When the rules have the place open: a day of the week, and from when to when on it, in minutes from
   * its midnight; past 1440 is the next day. A rule of days alone is all day.
   */
  def spans(rules: Seq[Rule]): Seq[(Int, Int, Int)] =
    for {
      rule <- rules
      day <- rule.days
      (from, to) <- if (rule.hours.isEmpty) Seq(0 -> Day24) else rule.hours
    } yield (day, from, if (to > from) to else to + Day24)

  private val locale: Locale = Locale.forLanguageTag(AhaWikiConfig.ContentLanguage)

  /** A day's short name in the site's language: `월`. The days are page content, so not the reader's language. */
  def dayName(day: Int): String = DayOfWeek.of(day).getDisplayName(TextStyle.SHORT, locale)

  /** The week's days, Monday first, with their names: a column of opening hours is filtered by them. */
  val weekdays: Seq[(String, Int)] = (1 to 7).map(day => dayName(day) -> day)

  /** `월–토`, `토·일`, `월·화·목–일`: a run of three days or more as its ends, the rest one by one. */
  def daysLabel(days: Seq[Int]): String = {
    val runs = days.foldLeft(Seq.empty[(Int, Int)]) {
      case (init :+ ((from, to)), day) if day == to + 1 => init :+ (from -> day)
      case (acc, day) => acc :+ (day -> day)
    }
    runs.flatMap {
      case (from, to) if to - from >= 2 => Seq(s"${dayName(from)}–${dayName(to)}")
      case (from, to) => (from to to).map(dayName)
    }.mkString("·")
  }

  private def time(minutes: Int): String = f"${minutes / 60}%02d:${minutes % 60}%02d"

  /** `12:00–15:30`: each of a value's hours. */
  def hoursLabels(hours: Seq[(Int, Int)]): Seq[String] = hours.map { case (from, to) => s"${time(from)}–${time(to)}" }

  /**
   * How the values read, a line for each set of days, Monday's first: `화–일` with the values that
   * hold those days and the hours each says (`12:00–15:30`, `17:00–20:30`). A value of days alone
   * has a line of its own with no hours. A value that does not read is a line of its own, `Left`.
   */
  case class Line(days: String, values: Seq[(String, Seq[String])])

  def lines(values: Seq[String]): Seq[Either[String, Line]] = {
    val parsed = values.map(v => v -> parse(v))
    val read = parsed.collect { case (v, Some(rule)) => (v, rule) }
      .groupBy { case (_, rule) => (rule.days, rule.hours.isEmpty) }
      .toSeq
      .sortBy { case ((days, allDay), _) => (days.headOption.getOrElse(8), allDay, days.size, days.mkString(",")) }
      .map { case ((days, _), group) =>
        Right(Line(daysLabel(days), group.sortBy(_._2.hours.headOption.map(_._1).getOrElse(0)).map { case (v, rule) => v -> hoursLabels(rule.hours) }))
      }
    read ++ parsed.collect { case (v, None) => Left(v) }
  }

  /**
   * The line's values with each hours as drawn: a comma after every one but the last, as part of
   * it. Drawn kept whole (PartClass), a comma of its own between two was a line of its own.
   */
  def drawn(line: Line): Seq[(String, Seq[String])] = {
    // How many hours stand before each value's, and after the last one's: all of them.
    val before = line.values.scanLeft(0) { case (sum, (_, labels)) => sum + labels.size }
    line.values.zip(before).map { case ((v, labels), sum) =>
      v -> labels.zipWithIndex.map { case (label, i) => if (sum + i + 1 < before.last) s"$label," else label }
    }
  }

  /** A line as text: `화–일 12:00–15:30, 17:00–20:30`. */
  def text(line: Either[String, Line]): String = line match {
    case Left(v) => v
    case Right(l) => (l.days +: drawn(l).flatMap(_._2)).mkString(" ")
  }

  /**
   * The class a line's parts are drawn in -- the days, each hours -- which keeps each on one line
   * (wiki.less): a line breaks only between them. Until 2026-12-23 it broke after any dash, and a
   * map's table at a desktop's width had `17:00–` above `24:00`.
   */
  val PartClass = "openingHoursPart"

  def part(text: String): String = s"""<span class="$PartClass">${text.escapeHtml()}</span>"""

  /** A line as HTML, each of its parts kept whole. A value that does not read is its text. */
  def html(line: Either[String, Line]): String = line match {
    case Left(v) => v.escapeHtml()
    case Right(l) => (l.days +: drawn(l).flatMap(_._2)).map(part).mkString(" ")
  }

  /** The days the values say the place is open on, for a filter that asks for a day. */
  def openDays(values: Seq[String]): Seq[Int] = values.flatMap(parse).flatMap(_.days).distinct.sorted
}
