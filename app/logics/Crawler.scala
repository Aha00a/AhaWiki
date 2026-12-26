package logics

import org.jsoup.Connection
import org.jsoup.HttpStatusException
import org.jsoup.Jsoup
import org.jsoup.nodes.Document
import com.aha00a.commons.Implicits._
import play.api.Logger

import java.io.IOException
import java.net.URL
import scala.annotation.tailrec
import scala.concurrent.duration._
import scala.jdk.CollectionConverters._

class Crawler(document: Document) {
  val title: String = selectOg("title")
    .orElse(selectText(".profile_dsc .who")) // http://people.search.naver.com
    .orElse(selectText("#printArea > div.view_con01_box > dl > dt")) // http://www.rokps.or.kr
    .orElse(document.title().toOption)
    .getOrElse("")

  val description: String = selectOg("description")
    .orElse(selectText(".profile_dsc .dsc")) // http://people.search.naver.com
    .orElse(selectText("#printArea.view_bbstable")) // http://www.rokps.or.kr
    .orElse(document.body().text().toOption)
    .getOrElse("")

  val image: String = selectOg("image")
    .orElse(selectAttr(".profile_wrap .thmb_wrap .thmb .thmb_img", "src")) // http://people.search.naver.com
    .orElse(selectAttr("#printArea > div.view_con01_box > div > img", "abs:src")) // http://www.rokps.or.kr
    .orElse(selectAttr("link[rel=shortcut icon]",  "abs:href"))
    .getOrElse("")

  def selectOg(key: String): Option[String] = document
    .select(s"meta[property=og:$key]")
    .attr("content").toOption

  def selectText(selector: String): Option[String] = document
    .select(selector)
    .text()
    .replaceAll("""[\s\xA0]+""", " ")
    .toOption

  def selectAttr(selector: String, attr: String): Option[String] = document
    .select(selector)
    .attr(attr)
    .toOption
}

object Crawler {
  private val MaxRedirects = 10

  private val StatusTooManyRequests = 429

  /** The server at `url` says it is asked too often. `retryAfter` is how long it asks to be left
    * alone, None when it does not say so in seconds. Jsoup's own exception has the status alone. */
  class TooManyRequests(url: String, val retryAfter: Option[FiniteDuration])
    extends HttpStatusException(s"Too many requests, Retry-After ${retryAfter.fold("not said")(_.toString)}", StatusTooManyRequests, url)

  def fromUrl(url: String)(implicit logger: Logger): Crawler = {
    logger.info(s"Crawler\t$url")
    new Crawler(fetch(url, CrawlerUrlSafety.validateResolved))
  }

  /** The first `maxBytes` of the file at `url`, of any kind, or all of a shorter one. */
  def headOf(url: String, maxBytes: Int): Array[Byte] = fetchHead(url, maxBytes, CrawlerUrlSafety.validateResolved)

  private[logics] def fetch(url: String, validate: String => Either[String, Unit]): Document =
    answer(url, validate, _.maxBodySize(1024 * 1024)).parse()

  // The server is asked for that much and no more, and for the file as it is: the beginning of a
  // compressed one could not be unpacked. One that does not know `Range` sends all of it, and the
  // reading stops at maxBytes. Wikimedia's refuses many requests for whole files and hardly any for
  // their beginnings (wiki page Dev Cache, «PictureSize»). And it is asked for a picture: Java's own
  // Accept begins with text/html, and imgur sends whoever says so to the page the picture is on.
  private[logics] def fetchHead(url: String, maxBytes: Int, validate: String => Either[String, Unit]): Array[Byte] = {
    val response = answer(url, validate, _
      .maxBodySize(maxBytes)
      .ignoreContentType(true)
      .ignoreHttpErrors(true)
      .header("Range", s"bytes=0-${maxBytes - 1}")
      .header("Accept-Encoding", "identity")
      .header("Accept", "image/*,*/*;q=0.8")
    )
    response.statusCode() match {
      case StatusTooManyRequests => throw new TooManyRequests(url, Option(response.header("Retry-After")).flatMap(_.trim.toIntOption).map(_.seconds))
      case status if status >= 400 => throw new HttpStatusException("HTTP error fetching URL", status, url)
      case _ => response.bodyAsBytes()
    }
  }

  /**
   * What `url` answers, with every hop on the way to it checked.
   *
   * Jsoup would follow redirects by itself, and then only the first URL is ever checked: a public
   * page that answers "see http://127.0.0.1/" gets the crawler inside all the same. So Jsoup is
   * told not to follow, and each Location is checked like the first URL before it is fetched.
   * The check is here rather than in the callers so that no caller can fetch without it. Cookies
   * set on the way are carried along, as Jsoup carries them when it follows by itself -- some
   * sites set one on a redirect and want it back.
   *
   * `validate` is a parameter so a test can let a loopback server through; the application only
   * ever passes CrawlerUrlSafety.validateResolved. A refusal is an IOException with the reason,
   * which the endpoint answers as its error like any other failed fetch.
   */
  private def answer(url: String, validate: String => Either[String, Unit], ask: Connection => Connection): Connection.Response = {
    @tailrec def hop(url: String, cookies: Map[String, String], redirectsLeft: Int): Connection.Response = {
      validate(url).left.foreach(reason => throw new IOException(reason))
      val response = ask(Jsoup.connect(url))
        .userAgent("crawler.aha00a.com")
        .timeout(5000)
        .followRedirects(false)
        .cookies(cookies.asJava)
        .execute()
      val location = Option(response.header("Location")).filter(_ => response.statusCode() / 100 == 3)
      location match {
        case None => response
        case Some(_) if redirectsLeft <= 0 => throw new IOException("Too many redirects")
        case Some(to) => hop(new URL(new URL(url), to).toExternalForm, cookies ++ response.cookies().asScala, redirectsLeft - 1)
      }
    }
    hop(url, Map.empty, MaxRedirects)
  }

  def fromHtml(html: String) = new Crawler(Jsoup.parse(html))
}
