package models.tables

import java.sql.Connection
import anorm.BatchSql
import anorm.NamedParameter
import anorm._
import anorm.SqlParser.flatten
import anorm.SqlParser.int
import anorm.SqlParser.str
import com.aha00a.commons.Implicits.RichString
import models.tables

case class CalculatedSchemaOrg(page: String, cls: String, prop: String, value: String) {
  def and(a: String => Boolean): Boolean = a(page) && a(value)
  def or(a: String => Boolean): Boolean = a(page) || a(value)

  private val delimiter = ":"
  def toPageCls: String = Seq(page, cls).filterNot(_.isNullOrEmpty).mkString(delimiter)
  def toPageClsProp: String = Seq(page, cls, prop).filterNot(_.isNullOrEmpty).mkString(delimiter)
  def toPageClsPropValue: String = Seq(page, cls, prop, value).filterNot(_.isNullOrEmpty).mkString(delimiter)
  def toPageProp: String = Seq(page, prop).filterNot(_.isNullOrEmpty).mkString(delimiter)
}

object CalculatedSchemaOrg {

  //noinspection TypeAnnotation
  def tupled = (apply _).tupled

  def insert(seq: Seq[CalculatedSchemaOrg])(implicit connection: Connection, site: Site): Array[Int] = {
    if(seq.isEmpty) {
      Array[Int]()
    } else {
      val values = seq.map(s => Seq[NamedParameter](
        "site" -> site.seq,
        "page" -> s.page,
        "cls" -> s.cls,
        "prop" -> s.prop,
        "value" -> s.value
      ))
      BatchSql(
        "REPLACE INTO CalculatedSchemaOrg (site, page, cls, prop, value) values ({site}, {page}, {cls}, {prop}, {value})",
        values.head,
        values.tail: _*
      ).execute()
    }
  }

  case class ClsPropCnt(cls: String, prop: String, cnt: Int)
  case class ClsCnt(cls: String, cnt: Int)

  /** How many values each property has in the blocks of each of these classes, or of every class when none is named. */
  def selectPropCounts(classes: Seq[String])(implicit connection: Connection, site: Site): List[ClsPropCnt] = {
    val rows = if (classes.isEmpty) {
      SQL"SELECT cls, prop, COUNT(*) cnt FROM CalculatedSchemaOrg WHERE site = ${site.seq} AND prop <> '' GROUP BY cls, prop"
    } else {
      SQL"SELECT cls, prop, COUNT(*) cnt FROM CalculatedSchemaOrg WHERE site = ${site.seq} AND cls IN ($classes) AND prop <> '' GROUP BY cls, prop"
    }
    rows.as(str("cls") ~ str("prop") ~ int("cnt") *).map(flatten)
      .map(ClsPropCnt.tupled)
  }

  def selectClsCount()(implicit connection: Connection, site: Site): List[ClsCnt] = {
    SQL"""
        SELECT cls, COUNT(*) cnt
            FROM CalculatedSchemaOrg
            WHERE
                site = ${site.seq} AND
                cls <> ''
            GROUP BY cls
            ORDER BY cnt DESC, cls ASC
      """
      .as(str("cls") ~ int("cnt") *).map(flatten)
      .map(ClsCnt.tupled)
  }

  def selectWherePage(page: String)(implicit connection: Connection, site: Site): List[CalculatedSchemaOrg] = {
    SQL"SELECT page, cls, prop, value FROM CalculatedSchemaOrg WHERE site = ${site.seq} AND page = $page"
      .as(str("page") ~ str("cls") ~ str("prop") ~ str("value") *).map(flatten)
      .map(tables.CalculatedSchemaOrg.tupled)
  }

  /**
   * The row that says a page is one of these classes, for each such page and class. `classes` are
   * the names as they are: who means a class with those under it asks for them all
   * (logics.CalculatedSchemaOrg.classAndBelow), here and in what follows.
   */
  def selectWhereClsIn(classes: Seq[String])(implicit connection: Connection, site: Site): List[CalculatedSchemaOrg] = {
    if (classes.isEmpty) return List.empty
    SQL"SELECT page, cls, prop, value FROM CalculatedSchemaOrg WHERE site = ${site.seq} AND cls IN ($classes) AND prop = ''"
      .as(str("page") ~ str("cls") ~ str("prop") ~ str("value") *).map(flatten)
      .map(tables.CalculatedSchemaOrg.tupled)
  }

  /** `(page, property)` for each property a page has in a block of one of these classes, without its values. */
  def selectPropertiesWhereClsIn(classes: Seq[String])(implicit connection: Connection, site: Site): List[(String, String)] = {
    if (classes.isEmpty) return List.empty
    SQL"SELECT DISTINCT page, prop FROM CalculatedSchemaOrg WHERE site = ${site.seq} AND cls IN ($classes) AND prop <> ''"
      .as(str("page") ~ str("prop") *).map(flatten)
  }

  def selectWhereProp(prop: String)(implicit connection: Connection, site: Site): List[CalculatedSchemaOrg] = {
    SQL"SELECT page, cls, prop, value FROM CalculatedSchemaOrg WHERE site = ${site.seq} AND prop = $prop"
      .as(str("page") ~ str("cls") ~ str("prop") ~ str("value") *).map(flatten)
      .map(tables.CalculatedSchemaOrg.tupled)
  }

  /** MySQL ignores spaces at a value's end, so the caller compares the values once more. */
  def selectWherePropAndValue(prop: String, value: String)(implicit connection: Connection, site: Site): List[CalculatedSchemaOrg] = {
    SQL"SELECT page, cls, prop, value FROM CalculatedSchemaOrg WHERE site = ${site.seq} AND prop = $prop AND value = $value"
      .as(str("page") ~ str("cls") ~ str("prop") ~ str("value") *).map(flatten)
      .map(tables.CalculatedSchemaOrg.tupled)
  }

  /**
   * Each named page's colour (logics.PageColor): its own, else the one it inherits from a page it
   * is part of, else its class's (logics.PageColor.resolve). Four queries for any number of pages
   * -- the graph and the link preview ask for many at once.
   */
  def selectPageColorMap(pages: Seq[String])(implicit connection: Connection, site: Site): Map[String, String] = {
    val distinctPages = pages.distinct
    if (distinctPages.isEmpty) {
      Map.empty
    } else {
      def pageAnd(column: String) = (str("page") ~ str(column)).map { case page ~ value => page -> value }
      val own = selectOwnPageColorMap(distinctPages)
      val parents = SQL"""
        SELECT DISTINCT page, value FROM CalculatedSchemaOrg
        WHERE site = ${site.seq} AND prop IN (${logics.PageColor.InheritedThrough}) AND page IN ($distinctPages)
      """.as(pageAnd("value").*).groupMap(_._1)(_._2)
      val parentColour = selectOwnPageColorMap(parents.values.flatten.toSeq)
      val classes = SQL"""
        SELECT DISTINCT page, cls FROM CalculatedSchemaOrg
        WHERE site = ${site.seq} AND prop = '' AND page IN ($distinctPages)
      """.as(pageAnd("cls").*).groupMap(_._1)(_._2)
      distinctPages.flatMap { page =>
        logics.PageColor.resolve(own.get(page), parents.getOrElse(page, Seq()), parentColour.get, classes.getOrElse(page, Seq())).map(page -> _)
      }.toMap
    }
  }

  /**
   * Each named page's own colour, as its `#!Schema` block wrote it. Read from the rows the page
   * calculation already writes for every field, so the colour needs no column of its own and no
   * recalculation of pages that never set one. A page declaring several classes has a row per
   * class; the first valid wins.
   */
  def selectOwnPageColorMap(pages: Seq[String])(implicit connection: Connection, site: Site): Map[String, String] = {
    val distinctPages = pages.distinct
    if (distinctPages.isEmpty) {
      Map.empty
    } else {
      SQL"""
        SELECT page, value FROM CalculatedSchemaOrg
        WHERE site = ${site.seq} AND prop = ${logics.PageColor.Key} AND page IN ($distinctPages)
      """.as((str("page") ~ str("value")).map { case page ~ value => page -> value }.*)
        .flatMap { case (page, value) => logics.PageColor.parse(value).map(page -> _) }
        .groupMapReduce(_._1)(_._2)((first, _) => first)
    }
  }

  def selectWhereValue(value: String)(implicit connection: Connection, site: Site): List[CalculatedSchemaOrg] = {
    SQL"SELECT page, cls, prop, value FROM CalculatedSchemaOrg WHERE site = ${site.seq} AND prop <> '' AND value = $value"
      .as(str("page") ~ str("cls") ~ str("prop") ~ str("value") *).map(flatten)
      .map(tables.CalculatedSchemaOrg.tupled)
  }

  /**
   * The date properties whose value falls on one of these days, `MM-DD`, in any year or in none.
   *
   * `1815-12-10` is stored as itself and as `1815-12`; `--12-10`, which is how a date is written
   * when the year is not known (ISO 8601's reduced form), is stored as itself. So a day is either
   * `--MM-DD` exactly or four characters of year and then `-MM-DD`. The index leads with the value,
   * and a year is where a value begins, so the most it can do for a day of any year is to give the
   * values that begin with a digit -- the two bounds, which until 2026-12-27 were not here: every
   * row of the site was read, and for the three days around today three times. The caller applies
   * `InterpreterSchema.isDateKey` to what comes back, so `prop` need not agree with it to the letter.
   */
  def selectWhereDateOn(monthDays: Seq[String])(implicit connection: Connection, site: Site): List[CalculatedSchemaOrg] = if (monthDays.isEmpty) List() else {
    val withoutYear = monthDays.map(monthDay => s"--$monthDay")
    val afterYear = monthDays.map(monthDay => s"-$monthDay")
    SQL"""
        SELECT page, cls, prop, value
            FROM CalculatedSchemaOrg
            WHERE
                site = ${site.seq} AND
                (prop LIKE 'date%' OR prop LIKE '%Date') AND
                (value IN ($withoutYear) OR (value >= '1' AND value < 'A' AND SUBSTRING(value, 5) IN ($afterYear)))
      """
      .as(str("page") ~ str("cls") ~ str("prop") ~ str("value") *).map(flatten)
      .map(tables.CalculatedSchemaOrg.tupled)
  }

  /**
   * `(page, class)` for each of these classes a page declares -- or, when no class is named, for
   * every class of every page, capped as selectFacts is.
   *
   * The pages of a `#!Query`'s classes, and what the query shows as each page's `class`
   * (QueryEngine.ClassProp): one read for the two. Until 2026-12-25 this gave the pages alone, and
   * a list of films and books could not say which row was which.
   */
  def selectPageClasses(classes: Seq[String], limit: Int = 20000)(implicit connection: Connection, site: Site): Seq[(String, String)] = {
    val rows = if (classes.isEmpty) {
      SQL"SELECT DISTINCT page, cls FROM CalculatedSchemaOrg WHERE site = ${site.seq} AND cls <> '' LIMIT $limit"
    } else {
      SQL"SELECT DISTINCT page, cls FROM CalculatedSchemaOrg WHERE site = ${site.seq} AND cls IN ($classes)"
    }
    rows.as(str("page") ~ str("cls") *).map(flatten)
  }

  /**
   * `(page, prop, value)` for these properties, of the pages in these classes — or of every page
   * when no class is named.
   *
   * One row per distinct triple: a page that declares two classes has a row for each, and a query
   * that counted both would show its values twice. Capped, because a query on a property half the
   * wiki has should degrade to «the first rows» rather than read the table.
   */
  def selectFacts(props: Seq[String], classes: Seq[String], limit: Int = 20000)(implicit connection: Connection, site: Site): Seq[(String, String, String)] = {
    if (props.isEmpty) return Seq.empty
    val rows = if (classes.isEmpty) {
      SQL"""
          SELECT DISTINCT page, prop, value
              FROM CalculatedSchemaOrg
              WHERE site = ${site.seq} AND prop IN ($props) AND value <> ''
              LIMIT $limit
        """
    } else {
      SQL"""
          SELECT DISTINCT page, prop, value
              FROM CalculatedSchemaOrg
              WHERE site = ${site.seq} AND prop IN ($props) AND value <> '' AND
                  page IN (SELECT page FROM CalculatedSchemaOrg WHERE site = ${site.seq} AND cls IN ($classes))
              LIMIT $limit
        """
    }
    rows.as(str("page") ~ str("prop") ~ str("value") *).map(flatten)
  }

  def selectWherePageOrValue(pageOrValue: String)(implicit connection: Connection, site: Site): List[CalculatedSchemaOrg] = {
    SQL"""
        SELECT page, cls, prop, value
            FROM CalculatedSchemaOrg
            WHERE
                site = ${site.seq} AND
                value != '' AND
                (page = $pageOrValue OR value = $pageOrValue)
      """
      .as(str("page") ~ str("cls") ~ str("prop") ~ str("value") *).map(flatten)
      .map(tables.CalculatedSchemaOrg.tupled)
  }

  def selectWherePageOrValueIn(seq: Seq[String])(implicit connection: Connection, site: Site): Seq[CalculatedSchemaOrg] = {
    if(seq.isEmpty) {
      return Seq()
    }

    SQL"""
        SELECT page, cls, prop, value
            FROM CalculatedSchemaOrg
            WHERE
                site = ${site.seq} AND
                (page IN ($seq) OR value IN ($seq))
      """
      .as(str("page") ~ str("cls") ~ str("prop") ~ str("value") *).map(flatten)
      .map(tables.CalculatedSchemaOrg.tupled)
  }

  def delete(name: String)(implicit connection:Connection, site: Site): Int = {
    SQL"DELETE FROM CalculatedSchemaOrg WHERE site = ${site.seq} AND page = $name".executeUpdate()
  }
}
