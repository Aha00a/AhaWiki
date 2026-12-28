package logics.wikis

import java.time.LocalDate
import logics.wikis.RenderLimit.LimitedPattern
import scala.util.Try

/**
 * The part of `#!Query` that is a question about data, with no database and no HTML in it.
 *
 * A page's `#!Schema` blocks are rows of `(page, prop, value)` in `CalculatedSchemaOrg`. A query
 * says which pages to keep (`where`), which of their properties to show, how to order and group
 * them, and how many to take. It is the same idea as a Notion database view or an Obsidian Base,
 * over data the wiki already has — nothing is entered twice.
 *
 * A property can hold several values (`sameAs` does), so every condition is about the values as a
 * set: `=` holds when any value is equal, `!=` when none is. That is the question people mean, and
 * the one that does not change a page's answer when it gains a second value.
 */
object QueryEngine {
  val DefaultLimit = 100
  val MaxLimit = 500
  // map: the pages on a map, with a table under it (InterpreterQuery, since 2026-12-22).
  val Views: Set[String] = Set("table", "list", "map")
  /** The property a map places a page by. */
  val AddressProp: String = "address"
  /** The day an organization was dissolved (schema.org): of a place, that it has gone out of business. A map draws it so. */
  val DissolutionDateProp: String = "dissolutionDate"
  /** What a map reads of each page whether it shows it or not: where to put it, its colour, and whether it has gone out of business. */
  val MapProps: Seq[String] = Seq(AddressProp, PageRating.RatingValue, DissolutionDateProp)
  /**
   * The name a query reads what a page is by, since 2026-12-25: `show class`, and `where`, `sort`
   * and `group` as with a property. It is no schema.org property -- none has the name. Its values
   * are the classes the page's `#!Schema` blocks declare, which come with the facts
   * (InterpreterQuery.answer): of the classes the query names and those under them, the ones the
   * page has, so that in a list of films and books a film with a Rating block is a Movie; and every
   * class it declares when the query names none. A list of several classes had no way to say which
   * row was which: a novel among films in aha00a.com's KR History and Media read as one more film.
   *
   * It is the name the page wrote. `where class = Place` keeps, of what `#!Query Place` finds, the
   * pages that say Place themselves, without the restaurants: a class alone is asked for this way.
   */
  val ClassProp: String = "class"

  case class Condition(prop: String, op: String, value: String)

  case class Spec(
    classes: Seq[String],
    conditions: Seq[Condition],
    show: Seq[String],
    sortBy: Option[(String, Boolean)],
    group: Option[String],
    limit: Int,
    view: String,
  ) {
    /**
     * Every property the query reads — what the database has to be asked for. A map reads where each
     * page is and its rating even when it does not show them (MapProps).
     */
    def props: Seq[String] = (conditions.map(_.prop) ++ show ++ sortBy.map(_._1) ++ group ++ (if (view == "map") MapProps else Nil)).distinct

    /** Whether any line asks what the pages are (ClassProp). */
    def readsClasses: Boolean = props.contains(ClassProp)

    /** The properties to read from the pages' `#!Schema` values: what it reads but ClassProp, which is none of them. */
    def schemaProps: Seq[String] = props.filterNot(_ == ClassProp)

    /**
     * The column of a table (the page's name, then `show`) the rows come sorted by, and whether
     * downwards -- for the table to mark it. With groups it is the order inside each, which is what
     * a click on the column's heading makes too (InterpreterQuery.renderTable). None when no column
     * says the order: a sort by a property the table does not show, or groups on a map, which put
     * its table's rows in their order and are not drawn there.
     */
    def sortedColumn: Option[(Int, Boolean)] =
      if (group.isDefined && view == "map") None
      else sortBy match {
        case None => Some((0, false))
        case Some((prop, descending)) => show.indexOf(prop) match {
          case -1 => None
          case i => Some((i + 1, descending))
        }
      }
  }

  /** One page that answered, with the values of the properties the query read. */
  case class Row(page: String, values: Map[String, Seq[String]]) {
    /** What the page is grouped by. Of a date that is its year-month, so a date groups by month. */
    def first(prop: String): Option[String] = values.get(prop).flatMap(_.headOption)
    /** What the page is sorted by. Of a date, the date: by its year-month, the days of one month were ties. */
    def firstShown(prop: String): Option[String] = displayValues(values.getOrElse(prop, Seq.empty)).headOption
  }

  case class Result(rows: Seq[Row], total: Int)

  private val ValueOps = Set("=", "!=", "~", "!~", "<", "<=", ">", ">=", "md")
  private val BareOps = Set("has", "none")

  /**
   * The spec a block's header and body lines describe.
   *
   * `lines` are the body's tab-separated cells, as `InterpreterSchema.parse` reads them. A line this
   * does not know is an error rather than ignored: a misspelt `shwo` that silently showed nothing
   * would look like a query that matched nothing.
   */
  def parse(classes: Seq[String], lines: Seq[Seq[String]]): Either[String, Spec] = {
    var spec = Spec(classes, Seq.empty, Seq.empty, None, None, DefaultLimit, "table")
    val conditions = Seq.newBuilder[Condition]
    val show = Seq.newBuilder[String]
    val errors = Seq.newBuilder[String]

    lines.foreach {
      case Seq("where", prop, op) if BareOps.contains(op) =>
        conditions += Condition(prop, op, "")
      case Seq("where", prop, op, value) if ValueOps.contains(op) =>
        conditions += Condition(prop, op, value)
      case "where" +: rest =>
        errors += s"where takes `prop`, then ${BareOps.mkString("/")}, or one of ${ValueOps.mkString(" ")} and a value: ${rest.mkString(" ")}"
      case "show" +: props if props.nonEmpty =>
        show ++= props
      case Seq("sort", prop) =>
        spec = spec.copy(sortBy = Some((prop, false)))
      case Seq("sort", prop, direction) if Set("asc", "desc").contains(direction) =>
        spec = spec.copy(sortBy = Some((prop, direction == "desc")))
      case Seq("group", prop) =>
        spec = spec.copy(group = Some(prop))
      case Seq("limit", n) =>
        Try(n.toInt).toOption.filter(_ >= 1) match {
          case Some(v) => spec = spec.copy(limit = v.min(MaxLimit))
          case None => errors += s"limit takes a number of at least 1: $n"
        }
      case Seq("view", v) if Views.contains(v) =>
        spec = spec.copy(view = v)
      case Seq("view", v) =>
        errors += s"view is one of ${Views.toSeq.sorted.mkString(", ")}: $v"
      case other =>
        errors += s"Not a line a query knows: ${other.mkString(" ")}"
    }

    spec = spec.copy(conditions = conditions.result(), show = show.result())
    val found = errors.result()
    if (found.nonEmpty) Left(found.mkString("; "))
    else if (spec.classes.isEmpty && spec.conditions.isEmpty) Left("Name a class (`#!Query Person`) or give a `where` line: a query with neither would be every page.")
    else Right(spec)
  }

  /**
   * Run `spec` over `facts` — page to property to its values.
   *
   * `inClass` is the pages that belong to the query's classes, or None when it named none, in
   * which case every page in `facts` is a candidate and `where` alone decides.
   */
  def run(spec: Spec, facts: Map[String, Map[String, Seq[String]]], inClass: Option[Set[String]], today: LocalDate): Result = {
    val candidates = inClass.map(_.toSeq).getOrElse(facts.keys.toSeq)
    RenderLimit.spend(CostOfAsking * candidates.size * spec.conditions.size)
    val kept = candidates.filter(page => spec.conditions.forall(holds(_, facts.getOrElse(page, Map.empty), today)))

    val rows = kept.map(page => Row(page, facts.getOrElse(page, Map.empty)))
    val ordered = order(rows, spec)
    Result(ordered.take(spec.limit), ordered.size)
  }

  /** One condition asked of one page, in RenderLimit's characters. */
  private val CostOfAsking = 10L

  private def order(rows: Seq[Row], spec: Spec): Seq[Row] = {
    // Group first, then the sort inside each group; pages without the grouped property come last.
    val sorted = spec.sortBy match {
      case Some((prop, descending)) =>
        // A page with no value sorts last whichever way the order runs: it is missing, not smallest.
        val (having, lacking) = rows.partition(_.firstShown(prop).isDefined)
        val key = keyAmong(having.flatMap(_.firstShown(prop)))
        // Ties are by name, whichever way the order runs, so a result does not shuffle between renders.
        val ordered = having.sortWith { (a, b) =>
          val c = KeyOrdering.compare(key(a.firstShown(prop).get), key(b.firstShown(prop).get))
          if (c == 0) a.page < b.page else if (descending) c > 0 else c < 0
        }
        ordered ++ lacking.sortBy(_.page)
      case None => rows.sortBy(_.page)
    }
    spec.group match {
      case Some(prop) =>
        val (having, lacking) = sorted.partition(_.first(prop).isDefined)
        having.groupBy(_.first(prop).get).toSeq.sortBy(_._1).flatMap(_._2) ++ lacking
      case None => sorted
    }
  }

  /**
   * The rows `run` gave back, group by group: the value each group's pages share -- None for the
   * pages without one -- and those rows, in the order `run` has put both in.
   */
  def groups(rows: Seq[Row], prop: String): Seq[(Option[String], Seq[Row])] = {
    val inGroup = rows.groupBy(_.first(prop))
    rows.map(_.first(prop)).distinct.map(group => group -> inGroup(group))
  }

  /**
   * The values to show for a property.
   *
   * `#!Schema` stores a date as itself and also as its year and month (`1972-10-17`, `1972-10`), so
   * that pages can be found by month. Showing both reads as two birthdays. A year-month that is only
   * the beginning of another value of the same property is dropped from what is shown; it stays in
   * the data, where the month lookup wants it.
   */
  def displayValues(values: Seq[String]): Seq[String] = {
    val beginnings = values.iterator.filter(v => v.length > 7 && v.charAt(7) == '-').map(_.take(7)).toSet
    values.filterNot(v => beginnings.contains(v) && YearMonth.matches(v))
  }

  /**
   * Whether a value is a number that names nothing, as a rating does. A year is not one: it is the
   * name of a page. Linked like other values, `9.0` read as a page nobody had written.
   */
  def isPlainNumber(value: String): Boolean = PlainNumber.matches(value) && !Year.matches(value)

  private sealed trait Key
  private case class Num(n: BigDecimal) extends Key
  private case class Text(s: String) extends Key

  private val Year = """^\d{4}$""".limited
  private val YearMonth = """^\d{4}-\d{2}$""".limited
  private val Date = """^\d{4}-\d{2}-\d{2}$""".limited
  private val PlainNumber = """^-?\d+(?:\.\d+)?$""".limited

  /**
   * How to read each of the `values` being compared with one another: numbers as numbers, everything else as text
   * -- so dates in ISO form sort as dates.
   *
   * A year written alone is a number by itself and a date among dates. `1923` next to `1910-08-29`
   * is read as text, which puts it where it belongs; as a number it came before every date.
   */
  private def keyAmong(values: Seq[String]): String => Key = {
    val dated = values.map(_.trim).exists(v => YearMonth.matches(v) || Date.matches(v))
    value => value.trim match {
      case year@Year() if dated => Text(year)
      case trimmed => Try(BigDecimal(trimmed)).toOption.map(Num).getOrElse(Text(value.toLowerCase))
    }
  }

  private object KeyOrdering extends Ordering[Key] {
    override def compare(a: Key, b: Key): Int = (a, b) match {
      case (Num(x), Num(y)) => x.compare(y)
      case (Text(x), Text(y)) => x.compare(y)
      case (Num(_), Text(_)) => -1 // numbers before text, so a column of mixed values is at least consistent
      case (Text(_), Num(_)) => 1
    }
  }

  /** `today` stands for the date in a value: an ISO date, or `--MM-DD` for `md`. */
  private def resolve(condition: Condition, today: LocalDate): String =
    if (condition.value == "today") {
      if (condition.op == "md") f"--${today.getMonthValue}%02d-${today.getDayOfMonth}%02d" else today.toString
    } else condition.value

  private val MonthDay = """^(?:\d{4}|-)-(\d{2})-(\d{2})$""".limited

  private def monthDayOf(value: String): Option[(String, String)] = value match {
    case MonthDay(m, d) => Some((m, d))
    case _ => None
  }

  private def holds(condition: Condition, values: Map[String, Seq[String]], today: LocalDate): Boolean = {
    val have = values.getOrElse(condition.prop, Seq.empty)
    val wanted = resolve(condition, today)
    condition.op match {
      case "has" => have.nonEmpty
      case "none" => have.isEmpty
      case "=" => have.exists(_.equalsIgnoreCase(wanted))
      case "!=" => !have.exists(_.equalsIgnoreCase(wanted))
      case "~" => have.exists(_.toLowerCase.contains(wanted.toLowerCase))
      case "!~" => !have.exists(_.toLowerCase.contains(wanted.toLowerCase))
      case "md" =>
        // The same month and day in any year, or in none: `--10-23` and `1815-10-23` are both October 23rd.
        val target = monthDayOf(wanted)
        target.isDefined && have.exists(v => monthDayOf(v) == target)
      case "<" | "<=" | ">" | ">=" =>
        // Asked about a day, a date answers as itself. The year-month kept beside it would answer
        // too, and `1980-05` is before `1980-05-17`, so 1980-05-18 was before the 17th.
        val compared = if (Date.matches(wanted)) displayValues(have) else have
        compared.exists { v =>
          val key = keyAmong(Seq(v, wanted))
          val c = KeyOrdering.compare(key(v), key(wanted))
          condition.op match { case "<" => c < 0; case "<=" => c <= 0; case ">" => c > 0; case _ => c >= 0 }
        }
      case _ => false
    }
  }
}
