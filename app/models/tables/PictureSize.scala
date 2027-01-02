package models.tables

import anorm.SqlParser.int
import anorm.SqlParser.str
import anorm._
import logics.PictureFile

import java.sql.Connection
import java.time.LocalDateTime

/**
 * How large the pictures of `#!Schema` blocks and of the pages' texts (PagePictures) are, by their
 * addresses (evolution 76). An attachment's is its object key.
 *
 * A row is a picture some page names. `width` and `height` are there once ServicePictureSize has
 * asked, and stay NULL for one whose file does not say. `dateAsked` is when that was, and NULL for
 * one to be asked.
 */
object PictureSize {
  /** The column's width. A longer address is not kept, and its picture has no place until it comes. */
  val MaxUrlLength: Int = 512

  /** How many pictures are looked at at a time, of a page and of a block. A text names as many as its
    * writer likes, a preview draws what anyone sends, and each picture kept here is a request to
    * somebody else's server. The most a page had when this was written was fifty-one; it was twenty
    * for the few hours that only a block's pictures were kept, of which no page had more than four. */
  val MaxAtATime: Int = 60

  private def lookedAt(urls: Seq[String]): Seq[String] = urls.distinct.filter(_.length <= MaxUrlLength).take(MaxAtATime)

  /** How long a size is believed. A smaller scan may be put in a poster's place, and in a block it is
    * drawn as wide as the page says until the wiki has asked again. */
  val AskAgainAfterDays: Int = 30

  /** And how long having none is: the picture is gone, its server was down, the file does not say.
    * A page that is only read is calculated once a day at the most, so an hour matters to one that is
    * saved and to one an administrator has calculated. It was a day until 2026-12-27: the engine had
    * learned that morning to ask better, and could not ask again before the next day. */
  val AskAgainForNoneAfterHours: Int = 1

  /** The sizes that are known, by address. */
  def select(urls: Seq[String])(implicit connection: Connection): Map[String, PictureFile.Size] = {
    val some = lookedAt(urls)
    if (some.isEmpty) Map.empty
    else SQL"SELECT url, width, height FROM PictureSize WHERE url IN ($some) AND width IS NOT NULL AND height IS NOT NULL"
      .as((str("url") ~ int("width") ~ int("height")).map { case url ~ width ~ height => url -> PictureFile.Size(width, height) }.*)
      .toMap
  }

  /**
   * Has these pictures asked about: the ones that are not here yet, and the ones it is time to ask
   * again. A page says so each time it is calculated, so a picture that is on no page any more is
   * not asked for ever.
   */
  def want(urls: Seq[String], now: LocalDateTime)(implicit connection: Connection): Unit =
    lookedAt(urls).foreach { url =>
      SQL"""
        INSERT INTO PictureSize (url) VALUES ($url)
        ON DUPLICATE KEY UPDATE dateAsked =
          CASE WHEN dateAsked < ${now.minusDays(AskAgainAfterDays)} OR (width IS NULL AND dateAsked < ${now.minusHours(AskAgainForNoneAfterHours)})
               THEN NULL
               ELSE dateAsked
          END
      """.executeUpdate()
    }

  /** The addresses to be asked. */
  def selectToAsk(limit: Int)(implicit connection: Connection): Seq[String] =
    SQL"SELECT url FROM PictureSize WHERE dateAsked IS NULL ORDER BY url LIMIT $limit".as(str("url").*)

  /**
   * A picture has a new address and is the same file: an attachment of a page that was renamed.
   * What is known of it goes along, so the page has its place for it from the first time it is
   * drawn under its new name. Anything kept for the new address goes: it was for another file.
   */
  def moved(from: String, to: String)(implicit connection: Connection): Int = {
    SQL"DELETE FROM PictureSize WHERE url = $to".executeUpdate()
    SQL"UPDATE PictureSize SET url = $to WHERE url = $from".executeUpdate()
  }

  /** What the address said, None when it gave no size: one that was known before is kept then. */
  def answered(url: String, size: Option[PictureFile.Size], dateAsked: LocalDateTime)(implicit connection: Connection): Int =
    SQL"""
      UPDATE PictureSize
         SET width = COALESCE(${size.map(_.width)}, width), height = COALESCE(${size.map(_.height)}, height), dateAsked = $dateAsked
       WHERE url = $url
    """.executeUpdate()
}
