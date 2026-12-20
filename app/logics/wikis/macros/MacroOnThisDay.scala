package logics.wikis.macros

import com.aha00a.commons.Implicits._
import com.aha00a.commons.utils.DateTimeUtil
import logics.ScreenLanguage
import logics.wikis.interpreters.InterpreterSchema
import logics.wikis.interpreters.ahaMark.AhaMarkLink
import models.ContextWikiPage
import models.tables.CalculatedSchemaOrg
import models.tables.Site

/**
 * The pages whose date properties fall on one month and day, whatever the year.
 *
 * This reads what the `#!Schema` blocks already put in the database — `birthDate 1815-12-10`
 * on a page makes that page an entry for December 10th — so nothing has to be written anywhere
 * for a page to appear. A date written without a year, `--10-23`, is an entry too: it is how a
 * birthday is written when the year is not the point, and it is listed after the dated ones.
 *
 * It answers "which pages have a date on this day", not "what happened". A page that was written
 * on the day, as a day page is, is a different question and not this macro's.
 */
object MacroOnThisDay extends TraitMacro {
  override def isBlock: Boolean = true

  /** A page, the property that put it on this day, and the full date — absent when the date had no year. */
  case class Entry(date: Option[String], prop: String, page: String)

  /**
   * A day a call lists: its month and day, as two-digit strings, and -- when the call is about
   * today -- which of the days around today it is.
   */
  case class Day(month: String, day: String, relative: Option[String] = None)

  override def toHtmlString(argument: String)(implicit wikiContext: ContextWikiPage): String =
    days(argument) match {
      case None => argumentError(argument)
      case Some(days) =>
        val rows = wikiContext.withConnection { implicit connection =>
          implicit val site: Site = wikiContext.site
          days.map(d => d -> CalculatedSchemaOrg.selectWhereDateOn(d.month, d.day))
        }
        val lists = rows.map { case (d, r) => d -> toEntries(r).filter(e => wikiContext.pageCanSee(e.page)) }
        lists match {
          case Seq((_, entries)) => toList(entries)
          case _ => lists.filter(_._2.nonEmpty).map { case (d, entries) => toDay(d, entries, ScreenLanguage.Language.current) }.mkString
        }
    }

  /**
   * The days this call is about.
   *
   * With no argument it is the page's own day when the page is named for one — `2026-10-24` or
   * `--10-24` — and today otherwise, so the same line placed on a day page, on a `--MM-DD` page
   * and on the front page each says what is natural there. Today comes with the day before and the
   * day after since 2026-12-21, at the owner's word. A full date is accepted and its year ignored,
   * which lets a day page pass its own name along.
   */
  def days(argument: String)(implicit wikiContext: ContextWikiPage): Option[Seq[Day]] =
    argument match {
      case "" | null => parse(wikiContext.name) match {
        case Some((m, d)) => Some(Seq(Day(m, d)))
        case None => Some(Seq(-1 -> "yesterday", 0 -> "today", 1 -> "tomorrow").map { case (offset, word) =>
          val date = wikiContext.localDateNow.plusDays(offset)
          Day(f"${date.getMonthValue}%02d", f"${date.getDayOfMonth}%02d", Some(word))
        })
      }
      case _ => parse(argument).map { case (m, d) => Seq(Day(m, d)) }
    }

  private def parse(s: String): Option[(String, String)] = s match {
    case DateTimeUtil.regexDashDashMonthDashDay(m, d) => Some(m -> d)
    case DateTimeUtil.regexIsoLocalDate(_, m, d) => Some(m -> d)
    case _ => None
  }

  /**
   * Dated entries newest first, then the undated ones; within one date, by page name.
   *
   * Newest first since 2026-11-21, at the owner's word -- it was oldest first, so the list began
   * with the most distant year and the recent ones were at the bottom.
   *
   * The same page appears once per property, not once per class it declares — the database holds a
   * row per class, and a page that is both a Person and a Thing was not born twice.
   */
  def toEntries(rows: Seq[CalculatedSchemaOrg]): Seq[Entry] =
    rows
      .filter(r => InterpreterSchema.isDateKey(r.prop))
      .map(r => Entry(dateOf(r.value), r.prop, r.page))
      .distinct
      .sortBy(e => (e.date.isEmpty, e.date.getOrElse(""), e.page, e.prop))(
        Ordering.Tuple4(Ordering.Boolean, Ordering.String.reverse, Ordering.String, Ordering.String))

  // Every entry shares the month and day, so ordering the dates as strings is ordering the years.
  private def dateOf(value: String): Option[String] = value match {
    case DateTimeUtil.regexIsoLocalDate(_, _, _) => Some(value)
    case _ => None
  }

  private def toList(entries: Seq[Entry])(implicit wikiContext: ContextWikiPage): String =
    if (entries.isEmpty) ""
    else entries.map(toListItem).mkString("<ul class=\"OnThisDay\">", "", "</ul>")

  /**
   * The word that says where a day is, in the reader's language (ScreenLanguage), since 2026-12-21
   * at the owner's word: until then it was the English word for everyone. The English word is also
   * the day's class, which the stylesheet reads, and stays so whatever the reader's language.
   */
  private val relativeWords: Map[String, ScreenLanguage.Text] = Map(
    "yesterday" -> ScreenLanguage.Text("어제", "yesterday"),
    "today" -> ScreenLanguage.Text("오늘", "today"),
    "tomorrow" -> ScreenLanguage.Text("내일", "tomorrow"),
  )

  /**
   * One of the days around today, under a line that says which; a day with nothing on it is left out.
   * The month and day go to that day's own list, `--MM-DD`; the word beside it says where the day
   * is, and goes nowhere.
   */
  def toDay(d: Day, entries: Seq[Entry], language: ScreenLanguage.Language)(implicit wikiContext: ContextWikiPage): String = {
    val word = d.relative.getOrElse("")
    val said = d.relative.flatMap(relativeWords.get).map(_(language)).getOrElse(word)
    val monthDay = AhaMarkLink(s"--${d.month}-${d.day}", s"${d.month}-${d.day}", noFollow = true).toHtmlString()
    s"""<div class="OnThisDayDay $word"><div class="OnThisDayCaption"><span class="monthDay">$monthDay</span> <span class="relative">$said</span></div>${toList(entries)}</div>"""
  }

  /**
   * A row: the date, the property and the page, each a link since 2026-12-21, at the owner's word.
   * The date goes to its day page and the property to the pages that have it, `schema:<property>`,
   * with schema.org's description as its title, as the `#!Schema` box draws a property; the
   * property keeps its own name, not the box's spaced one. A date without a year leaves its column
   * empty, for the stylesheet's dash. Day pages are as many as there are days, so the date's link,
   * like the page's, asks a crawler not to follow it.
   */
  def toListItem(e: Entry)(implicit wikiContext: ContextWikiPage): String = {
    val date = e.date.map(AhaMarkLink(_, noFollow = true).toHtmlString()).getOrElse("")
    val prop = logics.CalculatedSchemaOrg.mapProperty.get(e.prop).map(_.toXmlSpan(toTitleCase = false).toString).getOrElse(e.prop.escapeHtml())
    s"""<li><span class="date">$date</span> <span class="prop">$prop</span> ${AhaMarkLink(e.page, noFollow = true).toHtmlString()}</li>"""
  }
}
