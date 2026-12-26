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
 *
 * And it is not put off by a 429. The server this wiki runs on is told so now and then at this pace
 * too, and answered later. The first release took each for the answer: it kept the picture as one
 * that says no size and left the rest to the next run, which came to some two of Wikimedia's
 * pictures in five minutes (wiki page Dev Cache, «PictureSize»).
 */
@Singleton
class ServicePictureSize @Inject()(database: Database) extends Logging {
  import ServicePictureSize._

  // What reaches outside the process or waits, as members so that a spec can stand in for them.
  protected def head(url: String): Array[Byte] = Crawler.headOf(url, PictureFile.HeadBytes)
  protected def pause(duration: FiniteDuration): Unit = Thread.sleep(duration.toMillis)
  protected def now(): LocalDateTime = LocalDateTime.now()

  def askForMissing(): Unit = {
    // One that is refused to the end leaves the rest to the next run.
    @tailrec def ask(urls: Seq[String]): Unit = urls match {
      case url +: rest if askOne(url) && rest.nonEmpty =>
        pause(Pause)
        ask(rest)
      case _ => ()
    }
    ask(database.withConnection { implicit connection => PictureSize.selectToAsk(MaxPerRun) })
  }

  /** False when the server has said, as often as it was asked, that it is asked too often. */
  private def askOne(url: String): Boolean = {
    @tailrec def read(times: Int): Try[Option[PictureFile.Size]] = Try(PictureFile.sizeOf(head(url))) match {
      case answer if isRefusal(answer) && times > 1 =>
        pause(PauseWhenRefused)
        read(times - 1)
      case answer => answer
    }
    val answer = read(TimesWhenRefused)
    // Kept as asked whatever came of it, so that no address stands in the way of the others.
    database.withConnection { implicit connection => PictureSize.answered(url, answer.toOption.flatten, now()) }
    val said = answer.fold(_.toString, _.fold("does not say")(found => s"${found.width}x${found.height}"))
    logger.info(s"PictureSize\t$url\t$said")
    !isRefusal(answer)
  }

  private def isRefusal(answer: Try[_]): Boolean = answer match {
    case Failure(e: HttpStatusException) => e.getStatusCode == TooManyRequests
    case _ => false
  }
}

object ServicePictureSize {
  /** Between one picture and the next. */
  val Pause: FiniteDuration = 4.seconds

  /** Before a picture that was refused is asked again. Longer than the `Retry-After` that came with
    * a refusal, 1 and 10 seconds: Jsoup's exception does not carry the header. */
  val PauseWhenRefused: FiniteDuration = 30.seconds

  /** How many times a picture is asked before a refusal is taken for the answer. */
  val TimesWhenRefused: Int = 3

  /** How many a run asks. A run holds one of the scheduler's two threads: this many is seven minutes,
    * and twice that with as many refusals as there were on the first day. */
  val MaxPerRun: Int = 100

  private val TooManyRequests = 429
}
