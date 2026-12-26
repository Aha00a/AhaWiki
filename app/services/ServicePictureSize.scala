package services

import logics.Crawler
import logics.PictureFile
import models.tables.PictureSize
import org.jsoup.HttpStatusException
import play.api.Logging
import play.api.db.Database

import java.time.LocalDateTime
import javax.inject.Inject
import javax.inject.Singleton
import scala.annotation.tailrec
import scala.concurrent.duration._
import scala.util.Failure
import scala.util.Try

/**
 * Asks the pictures of `#!Schema` blocks how large they are and keeps the answers (PictureSize), so
 * that a page can keep a picture's place before it comes (InterpreterSchema).
 *
 * Apart from any page: a page is drawn without the size until it is known, and never waits for it.
 * ApplicationLifecycleHook runs this every few minutes.
 *
 * It goes slowly on purpose. Nearly every picture is Wikimedia's, and on 2026-12-27 its server
 * began to answer 429 to four requests a second after some thirty of them.
 */
@Singleton
class ServicePictureSize @Inject()(database: Database) extends Logging {
  import ServicePictureSize._

  // What reaches outside the process or waits, as members so that a spec can stand in for them.
  protected def head(url: String): Array[Byte] = Crawler.headOf(url, PictureFile.HeadBytes)
  protected def pause(): Unit = Thread.sleep(Pause.toMillis)
  protected def now(): LocalDateTime = LocalDateTime.now()

  def askForMissing(): Unit = {
    // One that is told it asks too often leaves the rest to the next run.
    @tailrec def ask(urls: Seq[String]): Unit = urls match {
      case url +: rest if askOne(url) && rest.nonEmpty =>
        pause()
        ask(rest)
      case _ => ()
    }
    ask(database.withConnection { implicit connection => PictureSize.selectToAsk(MaxPerRun) })
  }

  /** False when the server has said that it is asked too often. */
  private def askOne(url: String): Boolean = {
    val read = Try(PictureFile.sizeOf(head(url)))
    val size = read.toOption.flatten
    // Kept as asked whatever came of it, so that no address stands in the way of the others.
    database.withConnection { implicit connection => PictureSize.answered(url, size, now()) }
    val said = read.fold(_.toString, _.fold("does not say")(found => s"${found.width}x${found.height}"))
    logger.info(s"PictureSize\t$url\t$said")
    read match {
      case Failure(e: HttpStatusException) if e.getStatusCode == TooManyRequests => false
      case _ => true
    }
  }
}

object ServicePictureSize {
  /** Between one picture and the next. */
  val Pause: FiniteDuration = 4.seconds

  /** How many a run asks. A run holds one of the scheduler's two threads: this many is seven minutes. */
  val MaxPerRun: Int = 100

  private val TooManyRequests = 429
}
