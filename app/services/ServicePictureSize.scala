package services

import logics.ApplicationConf
import logics.AttachmentLogic
import logics.Crawler
import logics.PictureFile
import logics.wikis.macros.S3AttachmentUrlLogic
import models.tables.PictureSize
import play.api.Logging
import play.api.db.Database

import java.io.IOException
import java.io.UncheckedIOException
import java.net.SocketTimeoutException
import java.time.LocalDateTime
import javax.inject.Inject
import javax.inject.Singleton
import scala.collection.concurrent.TrieMap
import scala.concurrent.duration._
import scala.util.Failure
import scala.util.Success
import scala.util.Try

/**
 * Asks the pictures of the pages how large they are and keeps the answers (PictureSize), so that a
 * page can keep a picture's place before it comes (InterpreterSchema, PictureTag).
 *
 * Apart from any page: a page is drawn without the size until it is known, and never waits for it.
 * ApplicationLifecycleHook runs this every few minutes.
 *
 * It goes slowly on purpose. Nearly every picture is Wikimedia's, and on 2026-12-27 its server
 * began to answer 429 to four requests a second after some thirty of them.
 *
 * A 429 is not an answer about the picture, nor is one that does not come in time. Such a server is
 * left alone, for as long as it says when it does, and the picture is asked again then; the others
 * are asked meanwhile. The first releases asked again after half a minute, then kept the picture as
 * one that says no size, and stopped there: Commons, which wants ten minutes, stood in the way of
 * every other picture (wiki page Dev Cache, «PictureSize»). And until the last of that day's, being
 * slow once was taken for having no size, of six pictures among the first 868.
 */
@Singleton
class ServicePictureSize @Inject()(database: Database, applicationConf: ApplicationConf) extends Logging {
  import ServicePictureSize._

  // What reaches outside the process or waits, as members so that a spec can stand in for them.
  protected def head(url: String, bytes: Int): Array[Byte] = Crawler.headOf(url, bytes)
  protected def pause(duration: FiniteDuration): Unit = Thread.sleep(duration.toMillis)
  protected def now(): LocalDateTime = LocalDateTime.now()

  // Those who said they are asked too often or did not answer in time, by serverOf. In memory: an
  // instance that has just started asks once and is told again.
  private val refusals = TrieMap[String, Refusal]()

  def askForMissing(): Unit = {
    val missing = database.withConnection { implicit connection => PictureSize.selectToAsk(MaxLookedAt) }
    // One at a time from an iterator: what one picture is answered says which of the rest are asked.
    missing.iterator.filterNot(isLeftAlone).take(MaxPerRun).zipWithIndex.foreach { case (url, index) =>
      if (index > 0) pause(Pause)
      askOne(url)
    }
  }

  // An attachment is here by its object key, and is asked as a reader's browser asks for it: at an
  // address signed for the while.
  private def addressOf(url: String): Try[String] =
    if (!AttachmentLogic.isObjectKey(url)) Success(url)
    else S3AttachmentUrlLogic.generatePresignedUrl(applicationConf, url).fold(reason => Failure(new IOException(reason)), Success(_))

  private def isLeftAlone(url: String): Boolean = refusals.get(serverOf(url)).exists(_.until.isAfter(now()))

  // For how long to leave its server alone, None when this says something of the picture.
  private def leftAloneFor(failure: Throwable): Option[FiniteDuration] = failure match {
    case refusal: Crawler.TooManyRequests => Some(refusal.retryAfter.fold(LeftAlone)(_ max LeftAlone))
    case _: SocketTimeoutException => Some(LeftAlone)
    // So jsoup wraps it when the file has begun to come and then stops.
    case stopped: UncheckedIOException => leftAloneFor(stopped.getCause)
    case _ => None
  }

  private def sizeAt(address: String): Option[PictureFile.Size] = {
    val beginning = head(address, PictureFile.HeadBytes)
    if (!PictureFile.goesOn(beginning)) PictureFile.sizeOf(beginning)
    else {
      pause(Pause)
      PictureFile.sizeOf(head(address, PictureFile.LongHeadBytes))
    }
  }

  private def askOne(url: String): Unit = {
    val address = addressOf(url)
    val answer = address.flatMap(address => Try(sizeAt(address)))
    val timesRefused = answer.failed.toOption.flatMap(leftAloneFor) match {
      case Some(leftAlone) =>
        val inARow = refusals.get(serverOf(url)).fold(1)(_.inARow + 1)
        refusals(serverOf(url)) = Refusal(inARow, now().plusSeconds(leftAlone.toSeconds))
        inARow
      case None =>
        refusals -= serverOf(url)
        0
    }
    // Anything else is kept as asked whatever came of it, so that no address stands in the way of
    // the others, and so is a refusal in the end.
    if (timesRefused % TimesUntilTaken == 0) {
      database.withConnection { implicit connection => PictureSize.answered(url, answer.toOption.flatten, now()) }
    }
    // An exception names the address, and what signs an attachment's is not for a log.
    val said = answer.fold(_.toString.replace(address.getOrElse(url), url), _.fold("does not say")(found => s"${found.width}x${found.height}"))
    logger.info(s"PictureSize\t$url\t$said")
  }
}

object ServicePictureSize {
  /** Between one picture and the next. */
  val Pause: FiniteDuration = 4.seconds

  /** How long one who says it is asked too often is left alone at the least, and one who does not
    * answer in time. The first says for how long itself, and when that is longer it is kept to. */
  val LeftAlone: FiniteDuration = 10.minutes

  /** How many times in a row it is so before that is taken for the answer: two hours of it. One
    * that refuses everything, or is not there, is not to be asked for ever. */
  val TimesUntilTaken: Int = 12

  /** How many a run asks. A run holds one of the scheduler's two threads: this many is seven minutes. */
  val MaxPerRun: Int = 100

  /** And out of how many. Far more, for there to be others to ask while some are left alone. */
  val MaxLookedAt: Int = 10000

  private case class Refusal(inARow: Int, until: LocalDateTime)

  /** Who refuses when `url` is refused: its server, and on Wikimedia's the wiki the file belongs to.
    * That server refuses Commons' files and gives a Wikipedia's own at the same moment. */
  private def serverOf(url: String): String = {
    val parts = url.split("/", 6)
    parts.take(if (parts.lift(2).contains("upload.wikimedia.org")) 5 else 3).mkString("/")
  }
}
