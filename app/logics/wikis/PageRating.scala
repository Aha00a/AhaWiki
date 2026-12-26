package logics.wikis

import com.aha00a.commons.Implicits._
import logics.wikis.RenderLimit.LimitedPattern
import logics.wikis.interpreters.InterpreterSchema
import logics.wikis.interpreters.Interpreters
import models.ContextWikiPage
import models.PageContent
import play.api.libs.json.JsObject
import play.api.libs.json.JsString
import play.api.libs.json.Json

import java.sql.Connection
import scala.util.Try

/**
 * A page's `#!Schema Rating` block is the site's own rating of what the page is about, so it is
 * written as a Review of that thing rather than as a Rating on its own.
 *
 * Until 2026-11-22 the block wrote a Rating with the page's defaults -- `@id`, `url`, `name` --
 * which are the work's. A JSON-LD reader merges nodes that share an `@id`, so the page's work
 * became a work and a Rating at once, and nothing said the rating was of the work. It also had no
 * `bestRating`, which schema.org takes to be 5: every 9.0 on aha00a.com was nine out of five.
 *
 * The wiki text stays one line (`ratingValue 9.0`). Nesting the rating inside a Review block was
 * not done: it would make every rating heavier to write and every existing one wrong.
 *
 * Since 2026-12-18 the line can be set from where it is shown, without the editor: `rate` is what
 * that does to the text, `control` what is pressed, and `canRate` who sees it.
 */
object PageRating {
  /** What a rating is out of when the block does not say. Every rating written so far is out of 10. */
  val defaultBestRating: String = "10"

  /** The class of the block that holds a page's rating, beside the block of what the page is about. */
  val Cls: String = "Rating"

  /** Only Rating itself: AggregateRating and the other subclasses mean something else. */
  def isRating(parseResult: InterpreterSchema.ParseResult): Boolean = parseResult.schemaClasses == Seq(Cls)

  /**
   * The Review the block stands for. `itemReviewed` is the page URL, which is the `@id` every other
   * block on the page writes for its thing; `author` is the site, as it is for the page's Article.
   */
  def toReviewJsonLd(parseResult: InterpreterSchema.ParseResult, pageUrl: Option[String], host: Option[String]): Option[JsObject] =
    InterpreterSchema.toJsonLdObject(parseResult).map { rating =>
      // The block's lines are the Rating's, except those that say something of the Review itself.
      val ofTheReview = JsObject(reviewKeys.toSeq.flatMap(key => (rating \ key).toOption.map(key -> _)))
      val ofTheRating = reviewKeys.foldLeft(rating - "@context")(_ - _)
      // A block may hold a review and no rating: its rating taken out from where it is shown (rate).
      val reviewRating =
        if ((ofTheRating \ RatingValue).toOption.isEmpty) Json.obj()
        else Json.obj("reviewRating" -> (ofTheRating ++
          (if ((ofTheRating \ BestRating).isDefined) Json.obj() else Json.obj(BestRating -> defaultBestRating))))
      Json.obj("@context" -> "https://schema.org", "@type" -> "Review") ++
        JsObject(Seq(
          pageUrl.map(url => "@id" -> JsString(s"$url#review")),
          pageUrl.map(url => "itemReviewed" -> Json.obj("@id" -> url)),
          host.map(h => "author" -> Json.obj("@id" -> JsonLdId.organization(h))),
        ).flatten) ++
        ofTheReview ++
        reviewRating
    }

  /**
   * A Rating block's lines that belong to the Review rather than to its Rating: what the site wrote
   * of the thing. aha00a.com's restaurants carry the comment of the Restaurants table so (2026-12-22),
   * for that table to be made from their pages one day; the reviews written under a work's block, as
   * the page's own text, are not moved into it.
   */
  val ReviewBody: String = "reviewBody"
  val reviewKeys: Set[String] = Set(ReviewBody)

  val RatingValue: String = "ratingValue"
  private val BestRating = "bestRating"
  private val Written = """^\d{1,3}(?:\.\d)?$""".limited

  /**
   * Whether the reader may set `page`'s rating: one of the site's admins, who may edit the page.
   * It is what `Wiki.rating` asks before it saves, and what decides who is shown the button.
   *
   * The admins, because the block is the site's own rating (above) and is published as the site's
   * Review: an account that may edit a page is not thereby the one whose rating it is. For the
   * first day, 2026-12-18, whoever might edit the page could set it, and a wiki that lets every
   * account edit let every account rate.
   *
   * Such an account may still write the line in the editor, as it may any other line of the page;
   * the history says who did. Locking the line there too was not done. Neither was a rating for
   * each account -- an author on the block, and a list that shows one's own or the mean: that is
   * for when a second person wants to rate.
   */
  def mayRate(page: String)(implicit wikiContext: ContextWikiPage, connection: Connection): Boolean =
    logics.AdminLogic.isSiteAdminWhileDrawing(wikiContext.site.seq, wikiContext.requestWrapper) &&
      wikiContext.wikiPermission.isWritable(page, pageExists = true)

  /**
   * Whether the reader is shown `page`'s rating as something to press: a page that is there, that
   * they may rate, drawn for reading. Not in a preview -- the editor is open on the text then, and
   * a rating saved under it would make its own save a conflict.
   */
  def canRate(page: String)(implicit wikiContext: ContextWikiPage, connection: Connection): Boolean =
    wikiContext.renderingMode == RenderingMode.Normal &&
      wikiContext.setPageName.contains(page) &&
      mayRate(page)

  /**
   * The rating as something to press. AhaWiki.Rating.js opens a field on it and posts what is typed
   * to `Wiki.rating`. With no rating yet the button is empty, and the stylesheet draws a `+` in it:
   * a mark in the text would be what the column sorts and filters by.
   */
  def control(page: String, ratingValue: Option[String]): String = {
    val value = ratingValue.getOrElse("")
    val label = if (value.isEmpty) s""" aria-label="${s"Set the rating of $page".escapeHtmlAttribute()}"""" else ""
    s"""<button type="button" class="ratingEdit" title="Set the rating" data-page="${page.escapeHtmlAttribute()}" data-rating="${value.escapeHtmlAttribute()}"$label>${value.escapeHtml()}</button>"""
  }

  /** A page's text after `rate`, and the rating it then holds. */
  case class Rated(text: String, ratingValue: Option[String])

  /** A #!Schema block of a page, as the page draws it, and the lines of the text it is on (from 1). */
  private case class Block(parsed: InterpreterSchema.ParseResult, lineStart: Int, lineEnd: Int) {
    def field(key: String): Option[String] = parsed.seqSeqField.find(_.headOption.contains(key)).flatMap(_.lift(1))
  }

  /**
   * The page's #!Schema blocks, found the way the renderer finds them (InterpreterWiki): code spans
   * set aside first, so a block written in backticks to show how one is written is not one.
   */
  private def schemaBlocks(text: String): Seq[Block] = RenderLimit.whole {
    val interpreter = new ExtractConvertInjectInterpreter()
    interpreter.extract(new ExtractConvertInjectBackQuote().extract(text))
    interpreter.blocksWithLines.collect {
      case (body, lineStart, lineEnd) if Interpreters.getInterpreter(body).contains(InterpreterSchema) =>
        Block(InterpreterSchema.parse(PageContent(body)), lineStart, lineEnd)
    }
  }

  /**
   * `text` with the page's rating set to `input`, or taken out when `input` is empty.
   *
   * It is for a rating set from where it is shown -- a #!Query list, the page's own Rating block --
   * rather than in the editor, so it changes one line and returns every other as it was, line
   * endings included. A page with no rating gets the block under its first #!Schema block, which
   * is where a rating written by hand goes: the block of the thing the page is about.
   *
   * A rating is written with one decimal, `9` as `9.0`, as those written by hand are, and is at
   * most the block's `bestRating`, or `defaultBestRating` when it does not say.
   *
   * Left says why not, in words for the person who asked: the value is not a rating, the page has
   * nothing to rate, or the Rating block is written within a line, which is left to the editor
   * rather than guessed at.
   */
  def rate(text: String, input: String): Either[String, Rated] = RenderLimit.within {
    // Each line with its own line break, so that what is not changed comes back byte for byte.
    val lines = text.split("(?<=\n)", -1).toVector
    def breakOf(line: String): String = if (line.endsWith("\r\n")) "\r\n" else if (line.endsWith("\n")) "\n" else ""
    def wordsOf(line: String): String = line.stripSuffix(breakOf(line))
    val lineBreak = lines.map(breakOf).find(_.nonEmpty).getOrElse("\n")

    val blocks = schemaBlocks(text)
    val rating = blocks.find(block => isRating(block.parsed))
    def onLinesOfItsOwn(block: Block): Either[String, Block] = {
      val opensALine = wordsOf(lines(block.lineStart - 1)).trim.startsWith("[[[")
      val closesOne = wordsOf(lines(block.lineEnd - 1)).trim == "]]]"
      if (block.lineEnd > block.lineStart && opensALine && closesOne) Right(block)
      else Left("The page's Rating block is written within a line. Change it in the editor.")
    }
    def isRatingValueLine(line: String): Boolean =
      !line.startsWith("#") && wordsOf(line).split("\t").find(_.nonEmpty).contains(RatingValue)

    if (input.trim.isEmpty) {
      rating match {
        case None => Right(Rated(text, None))
        case Some(found) => onLinesOfItsOwn(found).map { block =>
          // A block that also holds a review keeps it, with the rating's line gone; one that holds
          // only the rating goes whole. Until 2026-12-22 every block went, and a review with it.
          if (found.parsed.seqSeqField.exists(_.headOption.exists(reviewKeys.contains)))
            Rated(lines.zipWithIndex.collect {
              case (line, i) if !(i >= block.lineStart && i < block.lineEnd - 1 && isRatingValueLine(line)) => line
            }.mkString, None)
          else
            Rated((lines.take(block.lineStart - 1) ++ lines.drop(block.lineEnd)).mkString, None)
        }
      }
    } else {
      val best = rating.flatMap(_.field(BestRating)).flatMap(v => Try(BigDecimal(v)).toOption).getOrElse(BigDecimal(defaultBestRating))
      normalize(input, best).flatMap { value =>
        val written = RatingValue + "\t" + value
        rating match {
          case Some(found) => onLinesOfItsOwn(found).map { block =>
            // The block's own lines lie between the one it opens on and the one it closes on.
            val changed = (block.lineStart until block.lineEnd - 1).find(i => isRatingValueLine(lines(i))) match {
              case Some(i) => lines.updated(i, written + breakOf(lines(i)))
              case None => (lines.take(block.lineEnd - 1) :+ (written + lineBreak)) ++ lines.drop(block.lineEnd - 1)
            }
            Rated(changed.mkString, Some(value))
          }
          case None => blocks.headOption match {
            case None => Left("The page has no #!Schema block for a rating to be about.")
            case Some(thing) =>
              val last = lines(thing.lineEnd - 1)
              val opening = "[[[#!Schema Rating"
              // A page may end on the block with no line break after it; the new block then ends the page the same way.
              val added =
                if (breakOf(last).isEmpty) Vector(last + lineBreak, opening + lineBreak, written + lineBreak, "]]]")
                else Vector(last, opening + breakOf(last), written + breakOf(last), "]]]" + breakOf(last))
              Right(Rated((lines.take(thing.lineEnd - 1) ++ added ++ lines.drop(thing.lineEnd)).mkString, Some(value)))
          }
        }
      }
    }
  }(reason => Left(s"The page is too much to read - $reason."))

  /** The rating as a page holds it, or why `input` is not one. */
  private def normalize(input: String, best: BigDecimal): Either[String, String] = input.trim match {
    case value@Written() if BigDecimal(value) <= best => Right(BigDecimal(value).setScale(1).toString)
    case value@Written() => Left(s"A rating is at most $best: $value")
    case other => Left(s"A rating is a number with at most one decimal, such as 7 or 7.5: $other")
  }
}
