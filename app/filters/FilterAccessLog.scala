package filters

import actors.ActorAccessLog
import org.apache.pekko.actor.ActorRef
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.pattern.after
import org.apache.pekko.stream.Materializer
import com.aha00a.commons.Implicits._
import com.aha00a.play.Implicits._
import logics.AhaWikiCache
import logics.ApplicationConf
import logics.SessionLogic
import logics.SiteLogic
import logics.security.IpRateLimiter
import logics.security.RobotsTxt
import logics.security.UriAttackDetector
import models.tables.IpDeny
import models.tables.Site
import play.api.Environment
import play.api.Logging
import play.api.db.Database
import play.api.http.Status.FORBIDDEN
import play.api.http.Status.INTERNAL_SERVER_ERROR
import play.api.libs.ws.WSClient
import play.api.mvc._

import javax.inject.Inject
import javax.inject.Named
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.duration._
import scala.util.Failure
import scala.util.Random
import scala.util.control.NonFatal


class FilterAccessLog @Inject()(
  implicit
  val mat: Materializer,
  actorSystem: ActorSystem,
  database: Database,
  environment: Environment,
  @Named("access-log-actor") actorAccessLog: ActorRef,
  applicationConf: ApplicationConf,
  ahaWikiCache: AhaWikiCache,
  wsClient: WSClient,
  executionContext: ExecutionContext,
  ipRateLimiter: IpRateLimiter,
) extends Filter with Logging {
  private val accessLogSampleRate = applicationConf.AhaWiki.accessLog.sampleRate().max(0.0).min(1.0)

  private def logRequest(method: String, status: Int, duration: Long, remoteAddress: String, uri: String, url: String, userAgent: String): Unit = {
    if (shouldLogAccessLog(status, uri)) logLine(method, status, duration, remoteAddress, url, userAgent)
  }

  private def logLine(method: String, status: Int, duration: Long, remoteAddress: String, url: String, userAgent: String): Unit =
    logger.info(Seq(f"${duration}%,12dms", method.padRight(7), status, remoteAddress.padRight(15), url, userAgent).mkString("\t"))

  private def shouldSkipAccessLogUri(uri: String): Boolean =
    uri.startsWith("/public/") || uri.startsWith("/assets/")

  private def sampled(): Boolean = Random.nextDouble() <= accessLogSampleRate

  private def shouldLogAccessLog(status: Int, uri: String): Boolean =
    !shouldSkipAccessLogUri(uri) && (status >= 400 || sampled())

  private def shouldInsertAccessLog(status: Int): Boolean =
    if (300 <= status && status < 400) false
    else if (400 <= status)            true
    else                               sampled()

  private def makeInsert(status: Int, duration: Int, ipDenySeq: Option[Long] = None)
                        (implicit site: Site, rh: RequestHeader): ActorAccessLog.Insert =
    ActorAccessLog.Insert(
      site = site,
      user = SessionLogic.getUser(rh).map(_.seq),
      ipDeny = ipDenySeq,
      method = rh.method,
      scheme = rh.scheme,
      host = rh.host,
      path = FilterAccessLog.loggable(rh.uri),
      remoteAddress = rh.remoteAddressWithXRealIp,
      userAgent = rh.userAgent.getOrElse(""),
      status = status,
      duration = duration,
    )

  private def enqueue(insert: ActorAccessLog.Insert): Unit =
    actorAccessLog ! insert

  private def enqueueAndDeny(insert: ActorAccessLog.Insert, reason: String): Unit =
    actorAccessLog ! ActorAccessLog.InsertAndDeny(insert, reason)

  private def rejectWithTarpit(label: String, startTime: Long)
                               (onLog: Int => Unit)
                               (implicit site: Site, rh: RequestHeader): Future[Result] = {
    val url = s"${rh.scheme}://${rh.host}${FilterAccessLog.loggable(rh.uri)}"
    logger.warn(s"\t\t${rh.method}\t$FORBIDDEN\t${rh.remoteAddressWithXRealIp}\t$label\t$url\t${rh.userAgent.getOrElse("")}")
    after(FilterAccessLog.tarpitDelay(), actorSystem.scheduler)({
      val duration = (System.currentTimeMillis - startTime).toInt
      logRequest(rh.method, FORBIDDEN, duration, rh.remoteAddressWithXRealIp, rh.uri, url, rh.userAgent.getOrElse(""))
      if (!shouldSkipAccessLogUri(rh.uri)) onLog(duration)
      Future(Results.Forbidden)
    })
  }

  private def rejectImmediately(label: String, startTime: Long)
                                (onLog: Int => Unit)
                                (implicit site: Site, rh: RequestHeader): Future[Result] = {
    val url = s"${rh.scheme}://${rh.host}${FilterAccessLog.loggable(rh.uri)}"
    val duration = (System.currentTimeMillis - startTime).toInt
    logger.warn(s"\t\t${rh.method}\t$FORBIDDEN\t${rh.remoteAddressWithXRealIp}\t$label\t$url\t${rh.userAgent.getOrElse("")}")
    logRequest(rh.method, FORBIDDEN, duration, rh.remoteAddressWithXRealIp, rh.uri, url, rh.userAgent.getOrElse(""))
    if (!shouldSkipAccessLogUri(rh.uri)) onLog(duration)
    Future.successful(Results.Forbidden)
  }

  // What robots.txt asks a crawler not to fetch, asked for by one that names itself. Written down at
  // the sample rate, as a page read is, and with no WARN: some 20,000 to 60,000 a day in December
  // 2026, each the expected answer to a known crawler. Written in full, as every other 403 is, they
  // would have been most of the access log and of AccessLog. The address is not banned: the same
  // crawlers fetch what robots.txt allows from the same addresses.
  private def refuseAsRobotsTxtAsks(startTime: Long)(implicit site: Site, rh: RequestHeader): Future[Result] = {
    if (!shouldSkipAccessLogUri(rh.uri) && sampled()) {
      val duration = (System.currentTimeMillis - startTime).toInt
      val url = s"${rh.scheme}://${rh.host}${FilterAccessLog.loggable(rh.uri)}"
      logLine(rh.method, FORBIDDEN, duration, rh.remoteAddressWithXRealIp, url, rh.userAgent.getOrElse(""))
      enqueue(makeInsert(FORBIDDEN, duration))
    }
    Future.successful(Results.Forbidden(FilterAccessLog.RobotsTxtRefusal))
  }

  override def apply(nextFilter: RequestHeader => Future[Result])(requestHeader: RequestHeader): Future[Result] = {
    val startTime              = System.currentTimeMillis
    implicit val rh: RequestHeader = requestHeader
    val remoteAddress          = rh.remoteAddressWithXRealIp
    val uri                    = rh.uri
    val url                    = s"${rh.scheme}://${rh.host}${FilterAccessLog.loggable(uri)}"

    // 운영자가 명시한 주소는 자동 차단보다 앞선다. 예전에는 IpDeny 검사가 화이트리스트보다
    // 먼저였고, IpDeny 는 행이 남아 있는 한 계속 403 이라 한 번 걸린 주소는 화이트리스트에
    // 넣어도 풀 방법이 없었다. 서버 자신의 EIP 가 두 달 막혀 있던 것이 그 결과다
    // (models.tables.IpDeny.Retention 주석 참고).
    val isWhitelisted    = applicationConf.AhaWiki.ipWhitelist().contains(remoteAddress)
    val isBannedInMemory = !isWhitelisted && ipRateLimiter.isKnownBanned(remoteAddress)
    val isCleanInMemory  = !isBannedInMemory && ipRateLimiter.isKnownClean(remoteAddress)
    // SiteLogic.get은 AhaWikiCacheMemoryDomainSite(메모리)만 사용하므로 connection 불필요
    implicit val site: Site = SiteLogic.get(rh.host)

    // Writes down a request that reached the application, and says how long it took.
    def written(status: Int): Int = {
      val duration = (System.currentTimeMillis - startTime).toInt
      logRequest(rh.method, status, duration, remoteAddress, uri, url, rh.userAgent.getOrElse(""))
      if (shouldSkipAccessLogUri(uri))
        logger.debug(s"Skip AccessLog insert: uri=$uri")
      else if (shouldInsertAccessLog(status))
        enqueue(makeInsert(status, duration))
      else
        logger.debug(s"Skip AccessLog insert by policy: status=$status")
      // Every referral, not a sample: one from another site is rare, and the sample would lose
      // most of them (evolution 73).
      models.tables.Referral.of(rh.method, status, uri, rh.host, rh.referer)
        .foreach(visit => actorAccessLog ! ActorAccessLog.Referral(site, visit))
      duration
    }

    val optionIpDeny: Option[IpDeny] =
      if (isWhitelisted || isBannedInMemory || isCleanInMemory) None
      else try database.withConnection { implicit connection =>
        val found = models.tables.IpDeny.selectLatest(remoteAddress)
        if (found.isDefined) ipRateLimiter.ban(remoteAddress)
        else ipRateLimiter.markClean(remoteAddress)
        found
      } catch {
        // The first thing here to need the database, for an address it has not seen. A request
        // that fails in it fails before reaching what is written down below, and until 2026-12-20
        // left nothing in the access log or in AccessLog: the 78 500s of 2026-12-07 04:10-04:12,
        // while the database was down for a patch, were in neither (wiki page Dev Logs). It is
        // written down as a request that fails further in is, and the exception goes on to the
        // error handler as it was. It is not let through as an address with no IpDeny: a page needs
        // the database right after this anyway (Wiki.renderView reads it from Page, and nothing
        // serves a page without it), so that would only move the same 500 one step in.
        case NonFatal(e) =>
          written(INTERNAL_SERVER_ERROR)
          throw e
      }

    if (isBannedInMemory || optionIpDeny.isDefined) {
      val label = if (isBannedInMemory) "IpDeny:Cache" else "IpDeny:DB"
      rejectWithTarpit(label, startTime) { duration =>
        enqueue(makeInsert(FORBIDDEN, duration, optionIpDeny.map(_.seq)))
      }
    } else if (!isWhitelisted && UriAttackDetector.isAttack(uri)) {
      ipRateLimiter.ban(remoteAddress)
      rejectWithTarpit("UriAttack", startTime) { duration =>
        enqueueAndDeny(makeInsert(FORBIDDEN, duration), url)
      }
    } else if (!isWhitelisted && RobotsTxt.refuses(rh.userAgent.getOrElse(""), uri)) {
      // Before the rate limiter, so that a request answered at no cost does not count towards
      // banning the address: the ban is for what costs.
      refuseAsRobotsTxtAsks(startTime)
    } else if (!isWhitelisted && ipRateLimiter.recordAndCheck(remoteAddress, uri)) {
      rejectImmediately("RateLimit", startTime) { duration =>
        enqueueAndDeny(makeInsert(FORBIDDEN, duration), s"RateLimit:$remoteAddress")
      }
    } else {
      nextFilter(requestHeader)
        // A request that ends in an exception has no Result here to read a status from: the error
        // handler answers it, further out than this filter. Until 2026-12-05 nothing was written
        // for one, so a day with a 500 in the log had none in the access log or in AccessLog.
        // The answer is always a 500 -- Play's default handler, which nothing here replaces; a
        // handler of our own that answers otherwise would have to be followed here. andThen, so
        // that the exception goes on to that handler as it was, whatever happens in the writing.
        .andThen { case Failure(_) => written(INTERNAL_SERVER_ERROR) }
        .map(result => result.withHeaders("Request-Time" -> written(result.header.status).toString))
    }
  }
}

object FilterAccessLog {
  /**
   * The address as it may be written down. The login's own addresses lose their query: it holds
   * Google's code (which anyone who reads it can redeem until it is used), the signed state, and
   * on a handoff the e-mail address in base64. Until 2026-11-21 an error answer to one of them was
   * written whole to the log file and to the AccessLog table, which a site's admins can read.
   */
  def loggable(uri: String): String =
    if (uri.startsWith("/google/oauth/")) uri.takeWhile(_ != '?') else uri

  /** The body of the 403 a crawler gets for what robots.txt disallows, for whoever runs it to read. */
  val RobotsTxtRefusal: String = "Disallowed by /robots.txt\n"

  // A tarpit has to answer before anything between it and the bot gives up on the connection.
  // Until 2026-10-02 it held for 1 to 6 or 11 minutes, and the server closes a connection idle for
  // play.server.http.idleTimeout (75s by default) -- so almost every tarpit ended in a reset, not a
  // 403. The proxy counts a reset against the instance, takes it out of rotation for a while, and
  // retries the request on the other one, which tarpits it too and is reset 75s later. One banned
  // bot was enough to leave the proxy with no live instance: 248 "no live upstreams" and 360
  // 75-second 502s on 2026-10-01, and ordinary readers got the 502s.
  //
  // 55s also stays under nginx's default proxy_read_timeout (60s), which would do the same. Still
  // long enough to make each request expensive for the bot. FilterAccessLogSpec holds the ceiling
  // under the configured idle timeout.
  val TarpitMin: FiniteDuration = 20.seconds
  val TarpitMax: FiniteDuration = 55.seconds

  def tarpitDelay(): FiniteDuration =
    TarpitMin + Random.nextLong((TarpitMax - TarpitMin).toMillis + 1).millis
}
