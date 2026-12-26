package models.tables

import anorm.SqlParser.{flatten, long, str}
import anorm._
import com.aha00a.commons.utils.SqlLikeUtil
import com.aha00a.commons.utils.StopWatch
import com.aha00a.play.AnormSqlParser.localDateTime
import models.PageLatestSummary

import java.sql.Connection
import java.sql.SQLIntegrityConstraintViolationException
import java.time.LocalDateTime

case class PageMeta(
  name: String,
  revision: Long,
  dateInserted: LocalDateTime,
  dateUpdated: Option[LocalDateTime],
  image: Option[String],
  description: Option[String],
  size: Long,
)

case class AdminPageMetaRow(name: String, revision: Long, dateUpdated: Option[LocalDateTime], image: Option[String], description: Option[String], size: Long)

object PageMeta {
  private val ImageMaxLength = 512
  private val DescriptionMaxLength = 512

  private def truncate(value: String, maxLength: Int): String = {
    if (value.length <= maxLength) value else value.take(maxLength)
  }

  private val rowParser = str("name") ~ long("revision") ~ localDateTime("dateInserted") ~ localDateTime("dateUpdated").? ~ str("image").? ~ str("description").? ~ long("size")
  private val rowParserPageLatestSummary = str("name") ~ long("revision") ~ localDateTime("dateTime") ~ long("user").? ~ str("image").? ~ str("description").? ~ long("size")

  /**
   * False, with nothing written, when the revision the row describes no longer exists.
   *
   * The caller is the page calculation, which runs after the request that asked for it: it reads
   * the latest revision, and before it gets here another request may delete that revision or
   * rename the page. The foreign key to Page then refuses the row. That is not an error --
   * whoever removed the revision queues a calculation of their own -- but it used to reach the
   * actor's supervisor as one, and an ERROR that means nothing hides the ones that do.
   *
   * The foreign key decides, rather than a look at Page beforehand, because a look beforehand is
   * the same race one step later. Any other constraint failure is still thrown.
   */
  def upsert(
    pageName: String,
    revision: Long,
    image: Option[String],
    description: Option[String],
    size: Long,
    dateUpdated: LocalDateTime = LocalDateTime.now(),
  )(implicit connection: Connection, site: Site): Boolean = {
    val savedImage = image.map(img => truncate(img, ImageMaxLength))
    val savedDescription = description.map(value => truncate(value, DescriptionMaxLength))
    try {
      SQL"""
        INSERT INTO PageMeta (site, name, revision, dateUpdated, image, description, size)
        VALUES (${site.seq}, $pageName, $revision, $dateUpdated, $savedImage, $savedDescription, $size)
        ON DUPLICATE KEY UPDATE
          revision = VALUES(revision),
          dateUpdated = VALUES(dateUpdated),
          image = VALUES(image),
          description = VALUES(description),
          size = VALUES(size)
      """.executeUpdate()
      true
    } catch {
      case _: SQLIntegrityConstraintViolationException if Page.selectSpecificRevision(pageName, revision.toInt).isEmpty => false
    }
  }

  def delete(name: String)(implicit connection: Connection, site: Site): Int = {
    SQL"DELETE FROM PageMeta WHERE site = ${site.seq} AND name = $name".executeUpdate()
  }

  //noinspection TypeAnnotation
  def tupled = (apply _).tupled


  def selectMissingPageNames(limit: Int = 1)(implicit connection: Connection, site: Site): List[String] = {
    val candidates = limit * 10
    scala.util.Random.shuffle(
      SQL"""
        SELECT p.name
        FROM (
          SELECT name, MAX(revision) AS revision
          FROM Page
          WHERE site = ${site.seq}
          GROUP BY name
        ) p
        LEFT JOIN PageMeta pm ON pm.site = ${site.seq} AND pm.name = p.name
        WHERE pm.name IS NULL
           OR pm.revision <> p.revision
        LIMIT $candidates
      """.as(SqlParser.str("name").*)
    ).take(limit)
  }


  def selectSeqName()(implicit connection: Connection, site: Site): Seq[String] = {
    SQL"""
      SELECT name
      FROM PageMeta
      WHERE site = ${site.seq}
      ORDER BY name DESC
    """.as(SqlParser.str("name").*)
  }
  def selectSeqPageLatestSummary()(implicit connection: Connection, site: Site): Seq[PageLatestSummary] = {
    StopWatch(s"DB\tSELECT\tAhaWikiCache.PageMeta.SeqPageLatestSummary.selectSeqPageLatestSummary site=${site.seq}") {
      SQL"""
      SELECT PM.name, PM.revision, P.dateTime, P.user, PM.image, PM.description, PM.size
      FROM PageMeta PM
      INNER JOIN Page P
        ON P.site = PM.site
        AND P.name = PM.name
        AND P.revision = PM.revision
      WHERE PM.site = ${site.seq}
      ORDER BY PM.name DESC
    """.as(rowParserPageLatestSummary.*).map(flatten).map(PageLatestSummary.tupled)
    }
  }


  private val adminPageMetaRowParser = str("name") ~ long("revision") ~ localDateTime("dateUpdated").? ~ str("image").? ~ str("description").? ~ long("size") map {
    case name ~ revision ~ dateUpdated ~ image ~ description ~ size =>
      AdminPageMetaRow(name, revision, dateUpdated, image, description, size)
  }

  def selectPagedForAdmin(page: Int, pageSize: Int, search: String, sortBy: String, sortOrder: String)(implicit connection: Connection, site: Site): Seq[AdminPageMetaRow] = {
    val normalizedSortBy = sortBy match {
      case "name" => "name"
      case "revision" => "revision"
      case "image" => "image"
      case "description" => "description"
      case "dateUpdated" => "dateUpdated"
      case "size" => "size"
      case _ => "dateUpdated"
    }
    val normalizedSortOrder = if (sortOrder.equalsIgnoreCase("asc")) "ASC" else "DESC"
    val offset = (page - 1).max(0) * pageSize
    val searchLike = SqlLikeUtil.containing(search.trim)
    SQL(s"""
      SELECT name, revision, dateUpdated, image, description, size
      FROM PageMeta
      WHERE site = {siteSeq}
        AND ({search} = '' OR name LIKE {searchLike} OR IFNULL(image, '') LIKE {searchLike} OR IFNULL(description, '') LIKE {searchLike})
      ORDER BY $normalizedSortBy $normalizedSortOrder
      LIMIT {pageSize} OFFSET {offset}
    """).on(
      "siteSeq" -> site.seq,
      "search" -> search,
      "searchLike" -> searchLike,
      "pageSize" -> pageSize,
      "offset" -> offset,
    ).as(adminPageMetaRowParser.*)
  }

  def countPagedForAdmin(search: String)(implicit connection: Connection, site: Site): Long = {
    val searchLike = SqlLikeUtil.containing(search.trim)
    SQL"""
      SELECT COUNT(*) count_value
      FROM PageMeta
      WHERE site = ${site.seq}
        AND ($search = '' OR name LIKE $searchLike OR IFNULL(image, '') LIKE $searchLike OR IFNULL(description, '') LIKE $searchLike)
    """.as(long("count_value").single)
  }

  /**
   * The other sites that hold a page of this name — the twin pages' sites.
   *
   * One query on `PageMeta_name_site_index`, which exists for it: every other key of the table
   * leads with `site`. Until 2026-11-01 the answer was read from each other site's cached page
   * list in turn (`SeqPageLatestSummary`): one Redis round trip per site to check the version
   * and a linear search of that site's whole list, on every page view, and again when the
   * Twin Pages section rendered. `PageMeta` is what those lists were built from, so the answer
   * is the same, only fresher — a list could be up to its TTL behind.
   */
  def selectSiteSeqsHavingPage(name: String, exceptSiteSeq: Long)(implicit connection: Connection): Seq[Long] = {
    SQL"""
      SELECT site
      FROM PageMeta
      WHERE name = $name AND site <> $exceptSiteSeq
      ORDER BY site
    """.as(long("site").*)
  }

  def select(name: String)(implicit connection: Connection, site: Site): Option[PageMeta] = {
    SQL"""
      SELECT name, revision, dateInserted, dateUpdated, image, description, size
      FROM PageMeta
      WHERE site = ${site.seq} AND name = $name
    """.as(rowParser.singleOpt).map(flatten).map(PageMeta.tupled)
  }

  def selectImageMap(names: Seq[String])(implicit connection: Connection, site: Site): Map[String, String] = {
    val distinctNames = names.distinct
    if (distinctNames.isEmpty) {
      Map.empty
    } else {
      SQL"""
        SELECT name, image
        FROM PageMeta
        WHERE site = ${site.seq}
          AND name IN ($distinctNames)
          AND image IS NOT NULL
          AND image <> ''
      """.as((str("name") ~ str("image")).map { case name ~ image => name -> image }.*).toMap
    }
  }
}
