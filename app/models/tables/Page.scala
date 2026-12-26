package models.tables

import anorm.SqlParser._
import anorm.SqlParser.long
import anorm.SqlParser.str
import anorm.SqlParser.bool
import anorm._
import com.aha00a.commons.Implicits._
import com.aha00a.commons.utils.RangeUtil
import com.aha00a.commons.utils.SqlLikeUtil
import com.aha00a.play.AnormSqlParser._
import models.WithDateTime
import models.tables

import java.sql.Connection
import java.sql.SQLIntegrityConstraintViolationException
import java.time.LocalDateTime
import scala.collection.immutable
import scala.util.matching.Regex

case class Page                        (name: String, revision: Long, dateTime: LocalDateTime, nickname: Option[String], user: Option[Long], remoteAddress: String, comment: String, isMinorEdit: Boolean, content: String, viaApi: Boolean = false, userApiKey: Option[Long] = None) extends WithDateTime
case class PageWithoutContent          (name: String, revision: Long, dateTime: LocalDateTime, nickname: Option[String], user: Option[Long], remoteAddress: String, comment: String, isMinorEdit: Boolean, viaApi: Boolean = false, userApiKey: Option[Long] = None, userApiKeyName: Option[String] = None) extends WithDateTime

case class SearchResult(name: String, dateTime: LocalDateTime, content: String) {

  def summarise(q: String): SearchResultSummary = {
    // The lines shown are the page's source, so a secret's value is replaced before they are cut.
    // A query that matched only the value then finds no line to show -- the page is still listed.
    val lines = logics.wikis.macros.MacroSecret.redact(content).splitLinesSkippingBlank().toSeq
    // Compiled once per page. It was once compiled per line, which on a common query meant one
    // compile for nearly every line of every page on the site.
    val pattern = s"(?i)${Regex.quote(q)}".r
    val hitLines = lines.indices.filter(i => pattern.findFirstIn(lines(i)).isDefined)
    tables.SearchResultSummary(
      name,
      hitLines
        .take(SearchResult.MaxHitLinesPerPage)
        .flatMap(RangeUtil.around(_, 3))
        .distinct
        .filter(lines.isDefinedAt)
        .splitBy((a, b) => a + 1 != b)
        .map(_.map(i => (i + 1, lines(i)))).toSeq,
      dateTime,
      math.max(0, hitLines.size - SearchResult.MaxHitLinesPerPage)
    )
  }
}

object SearchResult {
  /**
   * How many pages one search reads. A short query matches nearly every page, and each match
   * brings its whole latest content into the JVM: before this limit `/search?q=a` on the largest
   * site answered 14.6MB of HTML. The wiki page Dev Page has the measurements.
   */
  val MaxPages: Int = 100

  /**
   * How many matching lines of one page are shown, each with its context. Past this the page is
   * worth opening rather than reading here.
   */
  val MaxHitLinesPerPage: Int = 20
}

case class SearchResultSummary(name: String, summary:Seq[Seq[(Int, String)]], dateTime: LocalDateTime, hitLinesNotShown: Int = 0)


object Page {
  //noinspection TypeAnnotation
  def tupled = (apply _).tupled

  private val rowParserPage = str("name") ~ long("revision") ~ localDateTime("dateTime") ~ get[Option[String]]("nickname") ~ optionLong("user") ~str("remoteAddress") ~ str("comment") ~ bool("isMinorEdit") ~ str("content") ~ bool("viaApi") ~ optionLong("userApiKey")
  private val rowParserPageWithoutContent = str("name") ~ long("revision") ~ localDateTime("dateTime") ~ optionStr("nickname") ~ optionLong("user") ~str("remoteAddress") ~ str("comment") ~ bool("isMinorEdit") ~ bool("viaApi") ~ optionLong("userApiKey") ~ optionStr("userApiKeyName")
  private val rowParserSearchResult = str("name") ~ localDateTime("dateTime") ~ str("content")

  def selectCount()(implicit connection: Connection, site: Site): Long = {
    SQL"SELECT COUNT(*) cnt FROM Page WHERE site = ${site.seq}".as(long("cnt") single)
  }

  def select(name: String, revision: Int)(implicit connection: Connection, site: Site): Option[Page] = {
    if (revision == 0) {
      selectLastRevision(name)
    } else {
      selectSpecificRevision(name, revision)
    }
  }

  def selectLastRevision(name: String)(implicit connection: Connection, site: Site): Option[Page] = {
    //language=sql
    SQL"""
SELECT P.name, P.revision, dateTime, U.nickname AS nickname, P.`user` AS `user`, remoteAddress, comment, isMinorEdit, content, viaApi, P.userApiKey
    FROM Page P
    LEFT JOIN User U ON U.seq = P.user
    WHERE P.site = ${site.seq} AND P.name = $name
    ORDER BY revision DESC
    LIMIT 1
    """
      .as(rowParserPage singleOpt).map(flatten)
      .map(Page.tupled)
  }

  /** The latest revision number alone, for callers that would otherwise read the whole page for it. */
  def selectLastRevisionNumber(name: String)(implicit connection: Connection, site: Site): Option[Long] = {
    //language=sql
    SQL"""SELECT MAX(revision) AS revision FROM Page WHERE site = ${site.seq} AND name = $name"""
      .as(get[Option[Long]]("revision").single)
  }

  // `IN ()` is a syntax error, not an empty match -- see the same guard in GeocodeCache.select.
  // One caller checked before calling and the others had not needed to yet.
  def selectLastRevision(seqName: Seq[String])(implicit connection: Connection, site: Site): Seq[Page] = {
    if (seqName.isEmpty) return Seq.empty

    //language=sql
    SQL"""
SELECT P.name, P.revision, dateTime, U.nickname AS nickname, P.`user` AS `user`, remoteAddress, comment, isMinorEdit, content, viaApi, P.userApiKey
    FROM Page P
    LEFT JOIN User U ON U.seq = P.user
    WHERE P.site = ${site.seq} AND P.name IN ($seqName)
      AND P.revision = (
        SELECT MAX(P2.revision)
        FROM Page P2
        WHERE P2.site = P.site AND P2.name = P.name
      )
    ORDER BY P.name DESC
    """
      .as(rowParserPage *).map(flatten)
      .map(Page.tupled)
  }

  /**
   * Who created the page and when. Without the content: the one caller is the page view, which
   * shows the author and the date, and until 2026-11-01 read the first revision's whole text
   * for them on every view -- on a long page, the page over the wire a second time.
   */
  def selectFirstRevision(name: String)(implicit connection: Connection, site: Site): Option[PageWithoutContent] = {
    //language=sql
    SQL"""
SELECT P.name, revision, dateTime, U.nickname nickname, P.`user` AS `user`, remoteAddress, comment, isMinorEdit, viaApi, P.userApiKey, AK.name AS userApiKeyName
    FROM Page P
    LEFT JOIN User U ON U.seq = P.user
    LEFT JOIN UserApiKey AK ON AK.seq = P.userApiKey
    WHERE site = ${site.seq} AND P.name = $name
    ORDER BY revision ASC
    LIMIT 1
    """
      .as(rowParserPageWithoutContent singleOpt).map(flatten)
      .map(PageWithoutContent.tupled)
  }

  def selectSpecificRevision(name: String, revision: Int)(implicit connection: Connection, site: Site): Option[Page] = {
    //language=sql
    SQL"""
SELECT name, revision, dateTime, U.nickname nickname, P.`user` AS `user`, remoteAddress, comment, isMinorEdit, content, viaApi, P.userApiKey
    FROM Page P
    LEFT JOIN User U ON U.seq = P.user
    WHERE site = ${site.seq} AND name = $name AND revision = $revision
    """
      .as(rowParserPage singleOpt).map(flatten)
      .map(Page.tupled)
  }

  def selectHistory(name: String)(implicit connection: Connection, site: Site): List[PageWithoutContent] = {
    //language=sql
    SQL"""
SELECT P.name, revision, dateTime, U.nickname nickname, P.`user` AS `user`, remoteAddress, comment, isMinorEdit, viaApi, P.userApiKey, AK.name AS userApiKeyName
    FROM Page P
    LEFT JOIN User U ON U.seq = P.user
    LEFT JOIN UserApiKey AK ON AK.seq = P.userApiKey
    WHERE site = ${site.seq} AND P.name = $name
    ORDER BY revision DESC
    """
      .as(rowParserPageWithoutContent *).map(flatten)
      .map(PageWithoutContent.tupled)
  }

  /**
   * Folds every revision of a page, oldest first, holding at most `HistoryChunkSize` of them in
   * memory at a time.
   *
   * It used to read them all in one query, and the driver buffers a whole result set: blame on a
   * page with a long history held the full content of every revision at once, twice -- as the
   * driver's bytes and as Strings. Each chunk is a range read on the primary key.
   */
  def selectHistoryStream[T](name: String, t:T, f:(T, Page) => T)(implicit connection: Connection, site: Site): T = {
    @scala.annotation.tailrec
    def loop(acc: T, after: Long): T = {
      //language=sql
      val chunk = SQL"""
SELECT name, revision, dateTime, U.nickname nickname, P.`user` AS `user`, remoteAddress, comment, isMinorEdit, content, viaApi, P.userApiKey
    FROM Page P
    LEFT JOIN User U ON U.seq = P.user
    WHERE site = ${site.seq} AND name = $name AND revision > $after
    ORDER BY revision ASC
    LIMIT $HistoryChunkSize
    """
        .as(rowParserPage *).map(flatten).map(Page.tupled)
      chunk.lastOption match {
        case None => acc
        case Some(last) =>
          val folded = chunk.foldLeft(acc)(f)
          if (chunk.size < HistoryChunkSize) folded else loop(folded, last.revision)
      }
    }
    loop(t, 0L)
  }

  private val HistoryChunkSize: Int = 20

  def insert(p: Page)(implicit connection: Connection, site: Site): Option[Long] = {
    //language=sql
    SQL"""
INSERT INTO Page
    (site, name, revision, dateTime, `user`, remoteAddress, comment, isMinorEdit, viaApi, userApiKey, content) values
    (${site.seq}, ${p.name}, ${p.revision}, ${p.dateTime}, ${p.user.map(_.toString).getOrElse(null)}, ${p.remoteAddress}, ${p.comment}, ${p.isMinorEdit}, ${p.viaApi}, ${p.userApiKey.map(_.toString).getOrElse(null)}, ${p.content})
    """.executeInsert()
  }

  def deleteLinkCosignSimilarityTermFrequency(name: String)(implicit connection: Connection, site: Site): Int = {
    val linkCount = CalculatedLink.delete(name)
    val cosineSimilarityCount = CalculatedCosineSimilarity.delete(name)
    val termFrequencyCount = CalculatedTermFrequency.delete(name)
    val schemaOrgCount = CalculatedSchemaOrg.delete(name)
    val pageMetaCount = PageMeta.delete(name)
    linkCount + cosineSimilarityCount + termFrequencyCount + schemaOrgCount + pageMetaCount
  }

  def deleteWithRelatedData(name:String)(implicit connection: Connection, site: Site): Int = {
    LocalTransaction {
      deleteLinkCosignSimilarityTermFrequency(name)
      SQL"DELETE FROM Page WHERE site = ${site.seq} AND name = $name".executeUpdate()
    }
  }

  def deleteSpecificRevisionWithRelatedData(name:String, revision:Long)(implicit connection: Connection, site: Site): Int = {
    LocalTransaction {
      deleteLinkCosignSimilarityTermFrequency(name)
      try {
        SQL"DELETE FROM Page WHERE site = ${site.seq} AND name = $name AND revision = $revision".executeUpdate()
      } catch {
        case _: SQLIntegrityConstraintViolationException =>
          // async recalculation can re-insert calculated rows between delete and page removal
          deleteLinkCosignSimilarityTermFrequency(name)
          SQL"DELETE FROM Page WHERE site = ${site.seq} AND name = $name AND revision = $revision".executeUpdate()
      }
    }
  }

  def rename(name: String, newName: String)(implicit connection: Connection, site: Site): Int = {
    LocalTransaction {
      deleteLinkCosignSimilarityTermFrequency(name)
      SQL"UPDATE Page SET name = $newName WHERE site = ${site.seq} AND name = $name".executeUpdate()
    }
  }

  /**
   * Every page's name and the time of its first save: what «pages created per day» is counted
   * from.
   *
   * This was a `GROUP BY DATE_FORMAT(dateTime, ...)` that did the counting, until 2026-11-21. A
   * count made in SQL counts every page of the site, the ones the caller may not read among them,
   * so the rows come out by name and the caller keeps the ones it may show before it counts
   * (`Api.statistics`). It also stopped being SQL only MySQL runs, which no spec could reach.
   */
  def selectNameAndDateTimeOfFirstRevision()(implicit connection: Connection, site: Site): Seq[(String, LocalDateTime)] =
    SQL"SELECT name, dateTime FROM Page WHERE site = ${site.seq} AND revision = 1"
      .as(str("name") ~ localDateTime("dateTime") *).map(flatten)

  /**
   * At most `limit` pages: the page named exactly `q` first, then the most recently changed. Ask
   * for one more than you will show to learn whether there were more. Read permission is checked
   * by the caller afterwards, so a reader may see fewer than `limit` while more readable pages
   * exist further down.
   *
   * The latest revision of each page comes from `PageMeta`, which holds it per page. Until
   * 2026-11-01 it came from a `GROUP BY name` over every revision of the site, built into a
   * temporary table on every search. The difference is the calculation that fills `PageMeta`:
   * it runs right after a save but not in it, so for that moment a search reads the revision
   * before the save, and a page never calculated is not searched at all -- the page list has
   * the same gap, for the same reason (Dev Page).
   */
  def pageSearch(q:String, limit: Int)(implicit connection: Connection, site: Site): immutable.Seq[SearchResult] = {
    val qLike = SqlLikeUtil.containing(q)
    //language=sql
    SQL"""
SELECT P.name, P.dateTime, P.content
     FROM PageMeta PM
     INNER JOIN Page P ON P.site = PM.site AND P.name = PM.name AND P.revision = PM.revision
     WHERE
         PM.site = ${site.seq} AND (
             P.name LIKE $qLike COLLATE utf8mb4_general_ci OR
             P.content LIKE $qLike COLLATE utf8mb4_general_ci
         )
     ORDER BY CASE WHEN P.name = $q THEN 0 ELSE 1 END, P.dateTime DESC
     LIMIT $limit"""
      .as(rowParserSearchResult *).map(flatten).map((SearchResult.apply _).tupled)
  }
}
