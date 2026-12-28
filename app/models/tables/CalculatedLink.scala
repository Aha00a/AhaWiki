package models.tables

import anorm.BatchSql
import anorm.NamedParameter
import anorm.SqlParser.flatten
import anorm.SqlParser.long
import anorm.SqlParser.str
import anorm._
import models.tables

import java.sql.Connection

case class CalculatedLink(src:String, dst:String, alias:String) {

  import logics.wikis.PageNameLogic

  lazy val isIdentical: Boolean = src == dst
  lazy val isDstExternal: Boolean = PageNameLogic.isExternal(dst)

  def and(a: String => Boolean):Boolean = a(src) && a(dst)
  def or(a: String => Boolean):Boolean = a(src) || a(dst)
}

object CalculatedLink {
  /** The alias a page that is a redirect stores its one link with (InterpreterWiki.toSeqLink). */
  val RedirectAlias = "redirect"

  /**
   * Which pages are redirects, and to where, out of all of a site's links: a page whose only link
   * is stored as a redirect's. The pages' own text says it too, but reading the text of every page
   * of a wiki of four thousand took 13 seconds (2026-12-26); the two agreed on all 92 of its redirects.
   */
  def redirectsIn(links: Seq[CalculatedLink]): Map[String, String] =
    links.groupBy(_.src).collect { case (src, Seq(only)) if only.alias == RedirectAlias => src -> only.dst }


  //noinspection TypeAnnotation
  def tupled = (apply _).tupled

  private val rowParser = (str("src") ~ str("dst") ~ str("alias")).map(flatten).map(tables.CalculatedLink.tupled)

  case class DstMaxMinCount(dst: String, max: String, min: String, count: Long)
  /**
   * The day pages -- pages with a date in their name -- that link to each of these pages, as (dst, src),
   * the first day first: a place's visits (InterpreterMap). Until 2026-12-28 the query gave the first,
   * the last and how many, and no map could say in which years a place was gone to.
   */
  // `IN ()` is a syntax error, not an empty match -- see the same guard in GeocodeCache.select.
  def selectDstSrcWhereSrcIsDatePage(seqName: Seq[String])(implicit connection: Connection, site: Site): Seq[(String, String)] = {
    if (seqName.isEmpty) return Seq.empty

    SQL"""
        SELECT dst, src
            FROM CalculatedLink
            WHERE
                site = ${site.seq} AND
                dst IN ($seqName) AND
                src REGEXP '[0-9]{4}-(0[1-9]|1[012])-([012][0-9]|3[01])'
            ORDER BY dst, src
      """
      .as(str("dst") ~ str("src") *).map(flatten)
  }

  def select(name: String)(implicit connection: Connection, site: Site): List[CalculatedLink] = {
    SQL"""
        SELECT src, dst, alias
            FROM CalculatedLink
            WHERE
                site = ${site.seq} AND
                src != '' AND
                dst != '' AND
                (src = $name OR dst = $name)
      """
      .as(rowParser *)
  }

  /** The links the given pages have to others, in no order. */
  def selectWhereSrcIn(seqSrc: Seq[String])(implicit connection: Connection, site: Site): Seq[CalculatedLink] = {
    if (seqSrc.isEmpty) return Seq.empty

    SQL"SELECT src, dst, alias FROM CalculatedLink WHERE site = ${site.seq} AND src IN ($seqSrc) AND dst != ''"
      .as(rowParser *)
  }

  def selectDst(dst: String)(implicit connection: Connection, site: Site): List[CalculatedLink] = {
    SQL"SELECT src, dst, alias FROM CalculatedLink WHERE site = ${site.seq} AND dst = $dst"
      .as(rowParser *)
  }

  def selectAllButNotEmpty()(implicit connection: Connection, site: Site): List[CalculatedLink] = {
    SQL"SELECT src, dst, alias FROM CalculatedLink WHERE site = ${site.seq} AND src != '' AND dst != ''"
      .as(rowParser *)
  }

  def selectDistinctDstWhereDstIsYear()(implicit connection: Connection, site: Site): List[String] = {
    SQL"""SELECT DISTINCT(dst) dst FROM CalculatedLink WHERE site = ${site.seq} AND dst REGEXP '^[0-9]{4}$$' ORDER BY dst DESC"""
      .as(str("dst") *)
  }

  def insert(seq: Seq[CalculatedLink])(implicit connection: Connection, site: Site): Array[Int] = {
    if(seq.isEmpty) {
      Array[Int]()
    } else {
      val values = seq.map(s => Seq[NamedParameter](
        "site" -> site.seq,
        "src" -> s.src,
        "dst" -> s.dst,
        "alias" -> s.alias
      ))
      BatchSql(
        "REPLACE INTO CalculatedLink (site, src, dst, alias) values ({site}, {src}, {dst}, {alias})",
        values.head,
        values.tail: _*
      ).execute()
    }
  }

  def delete(name: String)(implicit connection:Connection, site: Site): Int = {
    SQL"DELETE FROM CalculatedLink WHERE site = ${site.seq} AND src = $name".executeUpdate()
  }
}
