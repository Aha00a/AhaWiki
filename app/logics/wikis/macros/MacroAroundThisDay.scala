package logics.wikis.macros

import com.aha00a.commons.Implicits._
import com.aha00a.commons.utils.DateTimeUtil
import com.aha00a.commons.utils.RangeUtil
import logics.ScreenLanguage.Language
import logics.ScreenLanguage.Text
import logics.wikis.PageImageUrl
import logics.wikis.PageNameUrl
import logics.wikis.interpreters.InterpreterSchema
import logics.wikis.interpreters.ahaMark.AhaMarkLink
import models.ContextWikiPage
import models.tables.CalculatedLink
import models.tables.CalculatedSchemaOrg
import models.tables.Site

import java.sql.Connection
import java.time.LocalDate
import java.time.format.TextStyle
import java.util.Locale
import scala.util.Try

/**
 * What the wiki has on a month and day and on those around it, whatever the year: the pages whose date
 * properties fall on them, and the day pages (`2024-12-27`) of their years.
 *
 * The first are read from what the `#!Schema` blocks already put in the database — `birthDate
 * 1815-12-10` on a page makes that page an entry for December 10th — so nothing has to be written
 * anywhere for a page to appear. A date written without a year, `--10-23`, is an entry too: it is how
 * a birthday is written when the year is not the point, and it is listed after the dated ones.
 *
 * The second came on 2026-12-27, at the owner's word. Until then this macro left them out as another
 * question, «which pages have a date on this day» not being «what was written on it» -- and a wiki
 * with a diary, where every day of the year has six of them, said nothing of it.
 *
 * Both are posters, since the same day: a page's picture, or what a day page says, and its name under
 * it. A day and those around it are a card, one under another (toCard); a day alone is its posters and no
 * more, and a day page has its own so, under its See Also, without asking (monthDayOfOtherYears).
 */
object MacroAroundThisDay extends TraitMacro {
  override def isBlock: Boolean = true

  /**
   * A page on a day: the full date — absent when the date had no year — the properties that put it
   * there, and the class it declares them in.
   */
  case class Entry(date: Option[String], props: Seq[String], page: String, cls: String)

  /**
   * A day page: its name, which is its date, what it says, and the address of its picture. Without one of
   * its own it may borrow one of `lent`, those of the pages it speaks of, the first of them first (lend).
   */
  case class DayPage(date: String, words: String, picture: Option[String], lent: Seq[String] = Seq())

  /**
   * A day a call lists: its month and day, as two-digit strings; in a card, the word that says where it is
   * from the day the card is about, and whether it is that one; and the year to say how long ago from.
   * Without that year the year itself is said.
   */
  case class Day(month: String, day: String, word: Option[Text] = None, isMain: Boolean = false, countedFrom: Option[Int] = None) {
    def monthDay: String = s"$month-$day"
  }

  override def toHtmlString(argument: String)(implicit wikiContext: ContextWikiPage): String =
    days(argument) match {
      case None => argumentError(argument)
      case Some(days) =>
        val language = Language.current
        wikiContext.withConnection { implicit connection =>
          val entries = entriesOn(days)
          val names = days.map(d => d -> dayPages(d)).toMap
          val (dayPageOf, pictureOf) = read(names.values.flatten.toSeq, entries.values.flatten.map(_.page).toSeq)
          val posters = days.map(d => toPosters(entries(d), names(d).map(dayPageOf), pictureOf, d.countedFrom, language))
          days match {
            case Seq(_) => posters.head
            case _ => toCard(days.zip(posters).map { case (d, of) => toDay(d, of, language) })
          }
        }
    }

  /**
   * The month and day of the day page being drawn, `12-27`, when other years have something on it
   * that its reader may see: whether its See Also has a section of them (Wiki.getAhaMarkAdditionalInfo),
   * which this macro then draws, that day alone. Day pages are looked for first, among names the request
   * already has; the database is asked only for a day that no other year has a page of.
   */
  def monthDayOfOtherYears(implicit wikiContext: ContextWikiPage, connection: Connection): Option[String] =
    wikiContext.name match {
      case DateTimeUtil.regexIsoLocalDate(_, m, d) =>
        val day = Day(m, d)
        Option.when(dayPages(day).nonEmpty || entriesOn(Seq(day)).values.exists(_.nonEmpty))(day.monthDay)
      case _ => None
    }

  /** How many days before and after come with a day when the call does not say, and the most it may ask for. */
  private val AroundByDefault = 1
  private val AroundAtMost = 7

  /**
   * The days this call is about, in the order they are drawn in: a day, and as many before and after it as
   * the call says, `--10-23, 3`, either half of which may be left out.
   *
   * Without a date it is the page's own day when the page is named for one — `2026-10-24` or
   * `--10-24` — and today otherwise, so the same line placed on a day page, on a `--MM-DD` page
   * and on the front page each says what is natural there. Of a full date the year says only by which
   * calendar the days around it are, so a day page can pass its own name along.
   *
   * Without a number it is one day each side, wherever it stands: today's came on 2026-12-21, those of a
   * `--MM-DD` page on 2026-12-27, and later that day every other's and the number, all at the owner's word.
   */
  def days(argument: String)(implicit wikiContext: ContextWikiPage): Option[Seq[Day]] =
    parseArgument(argument).map { case (named, around) =>
      named.orElse(parse(wikiContext.name)) match {
        // Each is counted from its own year, which is not today's for the days after December 31st.
        case None => spread(wikiContext.localDateNow, around, fromToday, day => Some(day.getYear))
        case Some((y, m, d)) =>
          // On a day page the year is said, not how long ago: a reader could not tell whether it was
          // counted from the page's year or from this one.
          val countedFrom = Option.when(!DateTimeUtil.regexIsoLocalDate.matches(wikiContext.name))(wikiContext.localDateNow.getYear)
          // A day no month has, `--02-30`, is beside no other.
          Try(LocalDate.of(y.toInt, m.toInt, d.toInt)).toOption
            .map(spread(_, around, fromADay, _ => countedFrom))
            .getOrElse(Seq(Day(m, d, isMain = true, countedFrom = countedFrom)))
      }
    }

  private def spread(date: LocalDate, around: Int, wordFor: Int => Option[Text], countedFrom: LocalDate => Option[Int]): Seq[Day] =
    RangeUtil.around(0, around).map { days =>
      val day = date.plusDays(days)
      Day(f"${day.getMonthValue}%02d", f"${day.getDayOfMonth}%02d", wordFor(days), isMain = days == 0, countedFrom(day))
    }

  /** What the day so many days after today is called, or before it when that is below 0. */
  private def fromToday(days: Int): Option[Text] = Some(days match {
    case -2 => Text("그저께", "the day before yesterday")
    case -1 => Text("어제", "yesterday")
    case 0 => Text("오늘", "today")
    case 1 => Text("내일", "tomorrow")
    case 2 => Text("모레", "the day after tomorrow")
    case _ if days < 0 => Text(s"${-days}일 전", s"${-days} days ago")
    case _ => Text(s"${days}일 뒤", s"in $days days")
  })

  /** The same from any other day, which has no word of its own. */
  private def fromADay(days: Int): Option[Text] = days match {
    case -1 => Some(Text("전날", "the day before"))
    case 0 => None
    case 1 => Some(Text("다음 날", "the day after"))
    case _ if days < 0 => Some(Text(s"${-days}일 전", s"${-days} days before"))
    case _ => Some(Text(s"${days}일 뒤", s"$days days after"))
  }

  /** The date and the number of days of `--10-23, 3`, of `--10-23`, of `3` or of nothing. */
  private def parseArgument(argument: String): Option[(Option[(String, String, String)], Int)] =
    argument.orEmpty.split(",", -1).map(_.trim) match {
      case Array("") => Some(None -> AroundByDefault)
      case Array(Around(days)) => Some(None -> days)
      case Array(date) => parse(date).map(Some(_) -> AroundByDefault)
      case Array(date, Around(days)) => parse(date).map(Some(_) -> days)
      case _ => None
    }

  // A number larger than the most is taken for the most, as [[RecentChanges]] takes one.
  private object Around {
    def unapply(s: String): Option[Int] = Option.when(s.matches("\\d+"))(s.toIntOption.getOrElse(AroundAtMost).min(AroundAtMost))
  }

  /**
   * A date's year, month and day. The year is for the calendar the days around it are by, so a date without
   * one has a leap year's, or February 29th would be beside no day.
   */
  private def parse(s: String): Option[(String, String, String)] = s match {
    case DateTimeUtil.regexIsoLocalDate(y, m, d) => Some((y, m, d))
    case DateTimeUtil.regexDashDashMonthDashDay(m, d) => Some(("2000", m, d))
    case _ => None
  }

  /**
   * What is on each of the days, in one question for all of them, of the pages the reader may see.
   * On a day page not what is on that very date: this is about its other years, and the Schema list
   * under the same See Also has that date's own. A date without a year is of every year, so the page
   * `--12-27` keeps it.
   */
  private def entriesOn(days: Seq[Day])(implicit wikiContext: ContextWikiPage, connection: Connection): Map[Day, Seq[Entry]] = {
    implicit val site: Site = wikiContext.site
    val rows = CalculatedSchemaOrg.selectWhereDateOn(days.map(_.monthDay))
      .filter(r => !fullDate(r.value).contains(wikiContext.name) && wikiContext.pageCanSee(r.page))
    days.map(d => d -> toEntries(rows.filter(_.value.endsWith(s"-${d.monthDay}")))).toMap
  }

  /**
   * The day pages of a day that the reader may see, newest first, but for the one this is drawn on.
   * Their names are among those the request already has, so this asks the database nothing.
   */
  def dayPages(d: Day)(implicit wikiContext: ContextWikiPage): Seq[String] =
    wikiContext.setPageNameByPermission.iterator
      .filter(name => name.endsWith(s"-${d.monthDay}") && DateTimeUtil.regexIsoLocalDate.matches(name) && name != wikiContext.name)
      .toSeq.sorted(Ordering.String.reverse)

  /**
   * What the day pages are drawn with, and the address of any page's picture. The pages' pictures and
   * descriptions are in the list of pages the reader may see, which the request already has, so the
   * database is asked one thing: what the day pages link to.
   */
  private def read(dayPages: Seq[String], pages: Seq[String])(implicit wikiContext: ContextWikiPage, connection: Connection): (String => DayPage, String => Option[String]) = {
    implicit val site: Site = wikiContext.site
    val links = CalculatedLink.selectWhereSrcIn(dayPages).groupBy(_.src).withDefaultValue(Seq())
    val wanted = (dayPages ++ pages ++ links.values.flatten.map(_.dst)).toSet
    val summaries = wikiContext.seqPageByPermission.iterator.filter(p => wanted(p.name)).map(p => p.name -> p).toMap
    val pictureOf = (page: String) => summaries.get(page).flatMap(_.image).map(PageImageUrl.forReader(_)).filter(_.nonEmpty)
    (date => toDayPage(date, summaries.get(date).flatMap(_.description).getOrElse(""), links(date), pictureOf), pictureOf)
  }

  /**
   * A day page, with the picture that is its own, when something is attached to it, and those of the pages
   * it speaks of -- the film seen that day. The links are stored in no order, so the words say which is
   * first.
   */
  def toDayPage(date: String, description: String, links: Seq[CalculatedLink], pictureOf: String => Option[String]): DayPage = {
    val words = wordsOf(date, description)
    val linked = links.sortBy { link =>
      val at = words.indexOf(link.alias.toOption.getOrElse(link.dst))
      (at < 0, at, link.dst)
    }.flatMap(link => pictureOf(link.dst)).distinct
    DayPage(date, words, pictureOf(date), linked)
  }

  /**
   * The day pages of one day, newest first, each without a picture of its own given the first of those it
   * may borrow that is not on the day already: with a page that has the day, or with another day page.
   *
   * Until 2026-12-27 it was the first, whatever else was there. A page written on the day it is about is
   * spoken of by that day's page, so the two stood side by side with one picture, and the owner asked
   * whether that was meant; on one day of the owner's wiki four day pages and the page they spoke of had
   * the same.
   */
  def lend(dayPages: Seq[DayPage], shown: Seq[String]): Seq[DayPage] = {
    val newestFirst = dayPages.sortBy(_.date)(Ordering.String.reverse)
    newestFirst.foldLeft((Seq[DayPage](), (shown ++ dayPages.flatMap(_.picture)).toSet)) { case ((drawn, taken), page) =>
      val picture = page.picture.orElse(page.lent.find(!taken(_)))
      (drawn :+ page.copy(picture = picture), taken ++ picture)
    }._1
  }

  /**
   * A day page's description without what every one of them begins with, its own date and weekday
   * (MacroDayHeader): the year is under the picture, and the day is over it. The weekday is in the
   * language of whoever had the description made.
   *
   * Every date it begins with goes, not only its own. A description is as old as its page's last
   * calculation (PageLogic.ViewRecalculationInterval), and one made before 2026-12-27 has the dates of
   * the links around the day before its words, twelve of them (Interpreters.toSnippet).
   */
  private def wordsOf(date: String, description: String): String = {
    val said = withoutLeadingDates(description)
    if (said == description) description
    else {
      val weekdays = Try(LocalDate.parse(date)).toOption.toSeq
        .flatMap(d => Seq(Locale.KOREAN, Locale.ENGLISH).map(d.getDayOfWeek.getDisplayName(TextStyle.SHORT, _)))
      weekdays.find(w => said == w || said.startsWith(s"$w ")).map(w => said.drop(w.length).trim).getOrElse(said)
    }
  }

  @scala.annotation.tailrec
  private def withoutLeadingDates(text: String): String = {
    val (word, rest) = text.span(_ != ' ')
    if (DateTimeUtil.regexIsoLocalDate.matches(word)) withoutLeadingDates(rest.trim) else text
  }

  /**
   * Dated entries newest first, then the undated ones; within one date, by page name.
   *
   * Newest first since 2026-11-21, at the owner's word -- it was oldest first, so the list began
   * with the most distant year and the recent ones were at the bottom.
   *
   * A page is one entry a date, whatever number of its properties hold it. Until 2026-12-27 it was one
   * a property, and a series published in one day was three rows: `startDate`, `datePublished` and
   * `endDate`.
   */
  def toEntries(rows: Seq[CalculatedSchemaOrg]): Seq[Entry] =
    rows
      .filter(r => InterpreterSchema.isDateKey(r.prop) && parse(r.value).isDefined)
      .groupBy(r => (fullDate(r.value), r.page))
      .map { case ((date, page), of) =>
        Entry(date, of.map(_.prop).distinct.sortBy(p => (propOrder.getOrElse(p, propWords.size), p)), page, of.map(_.cls).min)
      }
      .toSeq
      .sortBy(e => (e.date.isEmpty, e.date.getOrElse(""), e.page))(
        Ordering.Tuple3(Ordering.Boolean, Ordering.String.reverse, Ordering.String))

  // Every entry shares the month and day, so ordering the dates as strings is ordering the years.
  private def fullDate(value: String): Option[String] = Some(value).filter(DateTimeUtil.regexIsoLocalDate.matches(_))

  private def yearOf(date: String): String = date.take(4)

  /**
   * What a date says of a page, for the properties the wikis use, in the order one thing goes through
   * them, which is the order an entry of several names them in. Until 2026-12-27 it was the property's
   * name, `datePublished`; one that is not here still is.
   */
  private val propWords: Seq[(String, Text)] = Seq(
    "birthDate" -> Text("출생", "born"),
    "foundingDate" -> Text("설립", "founded"),
    "dateCreated" -> Text("만듦", "created"),
    "startDate" -> Text("시작", "began"),
    "datePublished" -> Text("공개", "published"),
    "releaseDate" -> Text("출시", "released"),
    "uploadDate" -> Text("올림", "uploaded"),
    "dateModified" -> Text("고침", "modified"),
    "endDate" -> Text("끝", "ended"),
    "dissolutionDate" -> Text("해산", "dissolved"),
    "deathDate" -> Text("사망", "died"),
  )
  private val propText: Map[String, Text] = propWords.toMap
  private val propOrder: Map[String, Int] = propWords.map(_._1).zipWithIndex.toMap

  /** The days of a card that have something on them, or nothing when none has. */
  def toCard(days: Seq[String]): String =
    if (days.forall(_.isEmpty)) "" else days.mkString("""<div class="days">""", "", "</div>")

  /**
   * One of a card's days, or nothing when nothing is on it. All of them have the same.
   *
   * For some hours of 2026-12-27 the day before and the day after were a line each, of names and years;
   * for some more today's day pages were a line of years; and then the two days had no day pages. The
   * owner missed each time what was left out: it was to be had only by going to each.
   */
  def toDay(d: Day, posters: String, language: Language)(implicit wikiContext: ContextWikiPage): String =
    if (posters.isEmpty) ""
    else s"""<div class="${if (d.isMain) "day main" else "day"}">${toCaption(d, language)}$posters</div>"""

  /**
   * What is on a day, newest first: the pages that have it as a date and its day pages in one order, on one
   * date the day page last, and what has no year at the end. For some hours of 2026-12-27 all the day pages
   * came after all the others, and a film of nine years ago stood before a day of two years ago.
   */
  def toPosters(entries: Seq[Entry], dayPages: Seq[DayPage], pictureOf: String => Option[String], countedFrom: Option[Int], language: Language)(implicit wikiContext: ContextWikiPage): String = {
    val pictures = entries.map(e => pictureOf(e.page))
    // The sort is stable, so on one date the entries keep their order and stay before the day page.
    val posters = (entries.zip(pictures).map { case (e, picture) => e.date.getOrElse("") -> toPoster(e, picture, countedFrom, language) } ++
      lend(dayPages, pictures.flatten).map(p => p.date -> toPoster(p, countedFrom, language))).sortBy(_._1)(Ordering.String.reverse).map(_._2)
    if (posters.isEmpty) "" else posters.mkString("""<div class="posters">""", "", "</div>")
  }

  /**
   * Which day it is. The month and day go to that day's own page, `--MM-DD`; the word before it, in the
   * reader's language since 2026-12-21, says where the day is, and goes nowhere.
   */
  private def toCaption(d: Day, language: Language)(implicit wikiContext: ContextWikiPage): String = {
    val said = d.word.map(text => s"<b>${text(language)}</b> ").getOrElse("")
    s"""<span class="when">$said${AhaMarkLink(s"--${d.monthDay}", d.monthDay, noFollow = true).toHtmlString()}</span>"""
  }

  /** When a date was, going to its day page: how long before the year it is counted from, or its year when there is none. */
  private def toWhen(date: String, countedFrom: Option[Int], language: Language)(implicit wikiContext: ContextWikiPage): String = {
    val year = yearOf(date)
    toDatePage(date, countedFrom.map(saidAgo(year.toInt, _, language)).getOrElse(year))
  }

  // Day pages are as many as there are days, so a link to one, like every link here, asks a crawler not to follow it.
  private def toDatePage(date: String, text: String)(implicit wikiContext: ContextWikiPage): String =
    AhaMarkLink(date, text, noFollow = true).toHtmlString()

  /**
   * A page's picture, its name, and what the day is to it and when that was.
   *
   * The stylesheet draws the mark of the page's class where the picture goes -- the mark is a link's
   * `::before`, by its class, as on every link to a class -- so it is there for a page that names no
   * picture, and for one whose picture does not come: that one takes itself out.
   */
  def toPoster(e: Entry, picture: Option[String], countedFrom: Option[Int], language: Language)(implicit wikiContext: ContextWikiPage): String = {
    val when = e.date.map(date => s"&nbsp;· ${toWhen(date, countedFrom, language)}").getOrElse("")
    s"""<div class="poster">${toPicture(e.page, s"picture ${AhaMarkLink.classMark(e.cls)}", picture)}""" +
      s"""<div class="name">${AhaMarkLink(e.page, noFollow = true).toHtmlString()}</div><div class="what">${toWords(e, language)}$when</div></div>"""
  }

  /**
   * A day page's: its year, how long ago that was, and what it says -- where the picture goes, when it
   * has none, and under the rest when it has. Few have one: 15 of 59 of the owner's wiki, counted on
   * 2026-12-27, the rest speaking only of pages that have no picture.
   */
  def toPoster(page: DayPage, countedFrom: Option[Int], language: Language)(implicit wikiContext: ContextWikiPage): String = {
    val words = page.words.escapeHtml()
    val when = countedFrom.map(_ => s"""<div class="what">${toWhen(page.date, countedFrom, language)}</div>""").getOrElse("")
    val name = s"""<div class="name">${toDatePage(page.date, yearOf(page.date))}</div>$when"""
    if (page.picture.isEmpty && words.nonEmpty)
      s"""<div class="poster dayPage"><a class="picture" href="/w/${PageNameUrl.encode(page.date)}" rel="nofollow" tabindex="-1"><span class="words">$words</span></a>$name</div>"""
    else {
      val under = if (words.isEmpty) "" else s"""<div class="words">$words</div>"""
      s"""<div class="poster dayPage">${toPicture(page.date, "picture", page.picture)}$name$under</div>"""
    }
  }

  // Another way to the page its name links to, so it is kept out of the way of a keyboard and a screen reader.
  private def toPicture(page: String, cls: String, picture: Option[String]): String = {
    val img = picture.map(src => s"""<img src="${src.escapeHtmlAttribute()}" alt="" loading="lazy" onerror="this.remove()"/>""").getOrElse("")
    s"""<a class="$cls" href="/w/${PageNameUrl.encode(page)}" rel="nofollow" tabindex="-1" aria-hidden="true">$img</a>"""
  }

  /** `9년 전`; a date in this year is `올해`, and one still to come `2년 뒤`. */
  def saidAgo(year: Int, thisYear: Int, language: Language): String = {
    val years = (thisYear - year).abs
    val inEnglish = if (years == 1) "1 year" else s"$years years"
    val text =
      if (year == thisYear) Text("올해", "this year")
      else if (year < thisYear) Text(s"${years}년 전", s"$inEnglish ago")
      else Text(s"${years}년 뒤", s"in $inEnglish")
    text(language)
  }

  /**
   * What the day is to the page, `시작·공개`, with a place for a line to end after each dot, since a
   * poster is narrower than three English words. Each word goes to the pages that have the property,
   * `schema:<property>`, with schema.org's description as its title, as the `#!Schema` box draws a
   * property. They have been links since 2026-12-21, at the owner's word.
   */
  private def toWords(e: Entry, language: Language): String = e.props.map { prop =>
    val word = propText.get(prop).map(_(language)).getOrElse(prop)
    logics.CalculatedSchemaOrg.mapProperty.get(prop).map(_.toXmlSpan(text = Some(word)).toString).getOrElse(word.escapeHtml())
  }.mkString("·<wbr/>")
}
