package filters

import anorm._
import anorm.SqlParser.int
import ch.qos.logback.classic.Level
import ch.qos.logback.classic.spi.ILoggingEvent
import ch.qos.logback.core.read.ListAppender
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import org.scalatest.BeforeAndAfterAll
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import org.slf4j.LoggerFactory
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.db.Database
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.mvc.RequestHeader
import play.api.mvc.Result
import play.api.mvc.Results
import play.api.test.FakeRequest
import play.api.test.Helpers._

import java.sql.DriverManager
import scala.concurrent.Future

/**
 * What FilterAccessLog writes down for a request that reached the application: a line in the log
 * and a row in AccessLog, each with the status the request was answered with.
 *
 * A request that ends in an exception has no Result for the filter to read a status from -- the
 * error handler answers it, further out -- and until 2026-12-05 nothing was written for it. A day
 * with one 500 in the log had none in the access log, and none in the table an admin reads.
 *
 * The other specs run without HTTP filters (TestApplication.baseConfiguration), so this one takes
 * the filter from the injector and hands it an action of its own.
 */
class FilterAccessLogRequestSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {

  private val dbName = TestApplication.randomDbName("filteraccesslog")
  private val host = "accesslog.example.com"

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(dbName))
      .overrides(bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi))
      .build()

  private def db: Database = app.injector.instanceOf[Database]

  // The filter logs through play.api.Logging, which names the logger after the class.
  private val filterLogger = LoggerFactory.getLogger(classOf[FilterAccessLog]).asInstanceOf[ch.qos.logback.classic.Logger]
  private val logged = new ListAppender[ILoggingEvent]
  private var levelBefore: Level = _

  override def beforeAll(): Unit = {
    super.beforeAll()
    Class.forName("org.h2.Driver")
    val connection = DriverManager.getConnection(TestApplication.h2Url(dbName), "sa", "")
    TestSchema.createAll()(connection)
    Seq(
      "INSERT INTO Site (seq, name, abbr) VALUES (1, 'AccessLog', 'accesslog')",
      s"INSERT INTO SiteDomain (site, domain) VALUES (1, '$host')",
    ).foreach(sql => SQL(sql).execute()(connection))
    connection.close()
    TestApplication.resetMemoryCaches()

    // Building the application configures logging again, which drops every appender: one added
    // before that collects nothing. So the application first.
    app
    levelBefore = filterLogger.getLevel
    filterLogger.setLevel(Level.INFO)
    logged.start()
    filterLogger.addAppender(logged)
  }

  override def afterAll(): Unit = {
    filterLogger.detachAppender(logged)
    filterLogger.setLevel(levelBefore)
    super.afterAll()
  }

  private def filter: FilterAccessLog = app.injector.instanceOf[FilterAccessLog]

  /** From the loopback address, which is always whitelisted: the filter's blocking steps are not what this checks. */
  private def request(uri: String, headers: (String, String)*): RequestHeader =
    FakeRequest(GET, uri).withHeaders((HOST -> host) +: headers: _*)

  // Typed, so that it is the filter's own apply that is called and not the one that wraps an EssentialAction.
  private def through(request: RequestHeader, action: RequestHeader => Future[Result]): Future[Result] =
    filter.apply(action)(request)

  private def answered(uri: String, result: Result, headers: (String, String)*): Result =
    await(through(request(uri, headers: _*), _ => Future.successful(result)))

  private def threw(uri: String, exception: Exception): Throwable =
    intercept[Exception](await(through(request(uri), _ => Future.failed(exception))))

  /** The status column of the log lines about this address, in the order they were written. */
  private def loggedStatuses(uri: String): Seq[String] =
    logged.list.toArray(Array.empty[ILoggingEvent]).toSeq
      .map(_.getFormattedMessage)
      .filter(_.contains(s"http://$host$uri\t"))
      .map(line => line.split("\t")(2))

  private def rowStatuses(uri: String): Seq[Int] = db.withConnection { implicit connection =>
    SQL"SELECT status FROM AccessLog WHERE uri = $uri ORDER BY seq".as(int("status").*)
  }

  /** The actor writes the rows, some time after the filter has answered. */
  private def rowStatusesOnceWritten(uri: String): Seq[Int] = {
    val deadline = System.currentTimeMillis() + 5000
    while (rowStatuses(uri).isEmpty && System.currentTimeMillis() < deadline) Thread.sleep(50)
    rowStatuses(uri)
  }

  "a request that ends in an exception" should {
    "be written down as a 500, in the log and in the table" in {
      threw("/w/Throws", new IllegalStateException("the action threw"))

      loggedStatuses("/w/Throws") mustBe Seq("500")
      rowStatusesOnceWritten("/w/Throws") mustBe Seq(500)
    }

    "still fail with the exception the action threw, for the error handler to answer" in {
      val exception = new IllegalStateException("the action threw")

      threw("/w/ThrowsTheSame", exception) must be theSameInstanceAs exception
    }
  }

  // An address the filter has not seen is looked up in IpDeny before anything else, and the lookup
  // needs the database. Down for a patch on 2026-12-07, it failed the lookup of 78 requests in
  // three minutes, and none of them was written down: they failed before the line above that writes
  // a failed request. Here the table is put out of the lookup's way, which fails it the same way.
  "a request whose address cannot be looked up" should {
    "be written down as a 500, and still fail with the lookup's exception" in {
      val uri = "/w/LookupFails"
      def rename(from: String, to: String): Unit = db.withConnection { implicit connection =>
        SQL(s"ALTER TABLE $from RENAME TO $to").execute()
      }
      rename("IpDeny", "IpDenyAway")
      val thrown =
        try intercept[Exception](await(through(request(uri, "X-Real-IP" -> "203.0.113.7"), _ => Future.successful(Results.Ok))))
        finally rename("IpDenyAway", "IpDeny")

      thrown mustBe a[java.sql.SQLException]
      loggedStatuses(uri) mustBe Seq("500")
      rowStatusesOnceWritten(uri) mustBe Seq(500)
    }
  }

  "a request that is answered" should {
    "be written down with the status it was answered with, and be told how long it took" in {
      val result = answered("/w/Missing", Results.NotFound)

      result.header.status mustBe NOT_FOUND
      result.header.headers.get("Request-Time").flatMap(_.toIntOption) mustBe defined
      loggedStatuses("/w/Missing") mustBe Seq("404")
      rowStatusesOnceWritten("/w/Missing") mustBe Seq(404)
    }
  }

  "a page read that a page on another host linked to" should {
    // ReferralSpec checks what counts and that the actor writes it; the line of the filter that
    // sends it to the actor is reached only here.
    "be counted as a referral" in {
      answered("/w/Landing", Results.Ok, REFERER -> "https://from.example.org/post?utm=1")

      def count: Option[Int] = db.withConnection { implicit connection =>
        SQL"SELECT `count` FROM Referral WHERE site = 1 AND source = 'from.example.org/post' AND landing = '/w/Landing'"
          .as(int("count").singleOpt)
      }
      val deadline = System.currentTimeMillis() + 5000
      while (count.isEmpty && System.currentTimeMillis() < deadline) Thread.sleep(50)
      count mustBe Some(1)
    }
  }

  "what is not written down" should {
    // The actor writes in the order it is sent, so once a later request's row is there, an
    // earlier one's would be too.
    def nothingWasWrittenFor(uri: String, after: String): Unit = {
      answered(after, Results.NotFound)
      rowStatusesOnceWritten(after) mustBe Seq(404)
      rowStatuses(uri) mustBe empty
      loggedStatuses(uri) mustBe empty
    }

    "stay so when it fails: a file under /public/" in {
      threw("/public/Throws.js", new IllegalStateException("the action threw"))

      nothingWasWrittenFor("/public/Throws.js", after = "/w/AfterPublic")
    }

    "be a request answered 200 when the sample rate is 0, as it is in the specs" in {
      val result = answered("/w/Read", Results.Ok)

      result.header.headers.get("Request-Time") mustBe defined
      nothingWasWrittenFor("/w/Read", after = "/w/AfterRead")
    }
  }
}
