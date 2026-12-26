package com.aha00a.services

import anorm.SQL
import ch.qos.logback.classic.spi.ILoggingEvent
import ch.qos.logback.core.read.ListAppender
import com.aha00a.tests.HarnessFixture
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import logics.ApplicationConf
import logics.Crawler
import logics.PictureFile.Size
import models.tables.PictureSize
import models.tables.Site
import org.jsoup.HttpStatusException
import org.jsoup.Jsoup
import org.jsoup.nodes.Document
import org.jsoup.nodes.Element
import org.scalatest.BeforeAndAfterAll
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import org.slf4j.LoggerFactory
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.db.Database
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.test.CSRFTokenHelper._
import play.api.test.FakeRequest
import play.api.test.Helpers._
import services.ServicePageCalculator
import services.ServicePictureSize

import java.io.IOException
import java.io.UncheckedIOException
import java.net.SocketTimeoutException
import java.nio.file.Files
import java.nio.file.Paths
import java.time.LocalDateTime
import scala.collection.mutable.ArrayBuffer
import scala.concurrent.duration._
import scala.jdk.CollectionConverters._

/** How a page comes to say how large its pictures are, those of its `#!Schema` blocks and those in its
  * text: calculating it has them asked about, the service asks -- the web stood in for here -- and they
  * are drawn with what it was told. A site of its own, because the memory caches are shared by every
  * spec in the JVM. */
class ServicePictureSizeSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {
  private val host = "picture-size.test"
  private val site = Site(96, "PictureSize", "PictureSize", host)

  private val poster = "https://pictures.test/poster.jpg"
  private val still = "https://pictures.test/still.png"
  // Written as «//pictures.test/로고.svg».
  private val logo = "https://pictures.test/%EB%A1%9C%EA%B3%A0.svg"
  private val gone = "https://pictures.test/gone.jpg"
  private val tooLong = "https://pictures.test/" + "a" * PictureSize.MaxUrlLength + ".jpg"

  private val pages = Seq(
    "Film" -> s"[[[#!Schema Movie\nname\tFilm\nimage\t$poster\t$still\nurl\thttps://film.test/\n]]]\n",
    "Program" -> s"[[[#!Schema SoftwareApplication\nname\tProgram\nlogo\t//pictures.test/로고.svg\n]]]\nA program.\n\n[[[#!Schema Rating\nratingValue\t8\n]]]\n",
    "Lost" -> s"[[[#!Schema Movie\nname\tLost\nimage\t$gone\n]]]\n",
    // A picture of the wiki's own, a name too long to keep, and one that is only written about.
    "Others" -> s"[[[#!Schema Thing\nimage\t/public/img/favicon.svg\nlogo\t$tooLong\n]]]\n`image\thttps://pictures.test/mentioned.jpg`\nhttps://pictures.test/linked.jpg\n",
  )

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(TestApplication.randomDbName("picture_size")))
      // An attachment's address is signed, which asks nobody.
      .configure("AhaWiki.aws.AWS_REGION" -> "eu-west-1", "AhaWiki.aws.AWS_ACCESS_KEY_ID" -> "test", "AhaWiki.aws.AWS_SECRET_ACCESS_KEY" -> "test", "AhaWiki.aws.s3.bucket" -> "test-bucket")
      .overrides(bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi))
      .build()

  private def database: Database = app.injector.instanceOf[Database]

  override def beforeAll(): Unit = {
    super.beforeAll()
    database.withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        s"INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (96, 'PictureSize', 'PictureSize', '$host')",
        s"INSERT INTO SiteDomain (site, domain) VALUES (96, '$host')",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (96, '', 'All', '', 'All', 1)",
        "INSERT INTO `User` (seq, nickname) VALUES (96, 'picturesize')",
      ).foreach(sql => SQL(sql).execute())
    }
    TestApplication.resetMemoryCaches()
    logics.AhaWikiCacheMemoryDomainSite.refresh()(database)
    pages.foreach { case (name, content) => save(name, content) }
  }

  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    super.afterAll()
  }

  private def save(name: String, content: String): Unit = {
    database.withConnection { implicit connection =>
      SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (96, {name}, 1, NOW(), 96, '127.0.0.1', '', {content})")
        .on("name" -> name, "content" -> content).execute()
    }
    calculate(name)
  }
  private def calculate(name: String): Unit =
    app.injector.instanceOf[ServicePageCalculator].calculate(site, name)(app.injector.instanceOf[models.WikiActors])

  private def toAsk: Seq[String] = database.withConnection { implicit connection => PictureSize.selectToAsk(100) }
  private def known(url: String): Option[Size] = database.withConnection { implicit connection => PictureSize.select(Seq(url)).get(url) }
  private def want(url: String, now: LocalDateTime): Unit = database.withConnection { implicit connection => PictureSize.want(Seq(url), now) }

  private def view(name: String): Document = Jsoup.parse(contentAsString(route(app, FakeRequest(GET, s"/w/$name").withHeaders(HOST -> host)).get))
  private def preview(name: String, text: String): Document =
    Jsoup.parse(contentAsString(route(app, FakeRequest(POST, "/preview").withHeaders(HOST -> host).withFormUrlEncodedBody("name" -> name, "text" -> text).withCSRFToken).get))
  private def pictures(name: String): Seq[Element] = view(name).select(".InterpreterSchema .schemaFieldImage img").asScala.toSeq
  private def drawn(name: String): Seq[(String, String, String)] = pictures(name).map(img => (img.attr("src"), img.attr("width"), img.attr("height")))

  // The pictures of a page's text: the address less what signs it, the width its author gave it, and
  // the size it keeps a place for. How it says so is PictureTagSpec's.
  private val styled = """(?:width: ([^;]+))?(?:; )?(?:aspect-ratio: auto (\d+) / (\d+); contain: .+)?""".r
  private def inText(document: Document): Seq[(String, String, Option[Size])] =
    document.select(".Macro.Image img, .Macro.Attachment img").asScala.toSeq.map { img =>
      val styled(width, sizeWidth, sizeHeight) = img.attr("style"): @unchecked
      (img.attr("src").takeWhile(_ != '?'), Option(width).getOrElse(""), Option(sizeWidth).map(w => Size(w.toInt, sizeHeight.toInt)))
    }

  // The page-picture harness has no server to ask. Its pages are files beside it, and their pictures are the
  // ones asked here: files beside it too, at `webOfHarness`. A name in `instead` is asked as another.
  private val webOfHarness = "https://pictures.test/film/"
  private def drawnForHarness(file: String, name: String, text: String, sections: String, instead: Map[String, String] = Map.empty): String = {
    val directory = Paths.get("test", "manual", "page-picture")
    save(name, text)
    new Watched({ case url if url.startsWith(webOfHarness) =>
      val picture = url.stripPrefix(webOfHarness)
      Files.readAllBytes(directory.resolve(instead.getOrElse(picture, picture)))
    }).askForMissing()
    val page = view(name)
    page.outputSettings.prettyPrint(false)
    val html = page.select(sections).asScala.map(_.outerHtml).mkString("", "\n", "\n")
    withClue(HarnessFixture.writeAgain(this)) {
      html mustBe HarnessFixture.read(directory.resolve(file), html)
    }
    html
  }

  private def svg(size: Size): Array[Byte] = s"""<svg width="${size.width}" height="${size.height}"/>""".getBytes("UTF-8")

  // The service with the web and the clock stood in for. What the web says is by the address.
  private class Watched(answers: PartialFunction[String, Array[Byte]], var clock: LocalDateTime = LocalDateTime.now()) extends ServicePictureSize(database, app.injector.instanceOf[ApplicationConf]) {
    val asked = ArrayBuffer[String]()
    val pauses = ArrayBuffer[FiniteDuration]()
    override protected def head(url: String, bytes: Int): Array[Byte] = { asked += url; answers.applyOrElse(url, (_: String) => throw new HttpStatusException("gone", 404, url)).take(bytes) }
    override protected def pause(duration: FiniteDuration): Unit = pauses += duration
    override protected def now(): LocalDateTime = clock
  }

  // What `service` logs meanwhile. It logs through play.api.Logging, which names the logger after the class.
  private def saidWhile(service: Watched)(f: => Unit): Seq[String] = {
    val logger = LoggerFactory.getLogger(service.getClass).asInstanceOf[ch.qos.logback.classic.Logger]
    val said = new ListAppender[ILoggingEvent]
    said.start()
    logger.addAppender(said)
    try f finally logger.detachAppender(said)
    said.list.asScala.toSeq.map(_.getFormattedMessage)
  }

  "A page that has been calculated" should {
    "have the pictures of its blocks asked about, by the addresses the blocks draw them from" in {
      toAsk mustBe Seq(logo, gone, poster, still)
      drawn("Film").map(_._1) mustBe Seq(poster, still)
      drawn("Program").map(_._1) mustBe Seq(logo)
    }

    "be drawn as before while nobody has said how large they are" in {
      Seq("Film", "Program", "Lost").flatMap(pictures).foreach { img =>
        img.hasAttr("width") mustBe false
        img.hasAttr("height") mustBe false
      }
    }
  }

  "The service" should {
    "ask each address once, with a pause between two, and the pages be drawn with what they said" in {
      val service = new Watched({ case `poster` => svg(Size(220, 326)); case `still` => svg(Size(640, 360)); case `logo` => "<svg/>".getBytes })
      service.askForMissing()
      service.asked.toSeq mustBe Seq(logo, gone, poster, still)
      service.pauses.toSeq mustBe Seq.fill(3)(ServicePictureSize.Pause)
      drawn("Film") mustBe Seq((poster, "220", "326"), (still, "640", "360"))
      // A file that names no size, and one that is not there.
      drawn("Program") mustBe Seq((logo, "", ""))
      drawn("Lost") mustBe Seq((gone, "", ""))

      // Each has answered, whatever it was. A page calculated again right after asks nobody.
      pages.foreach { case (name, _) => calculate(name) }
      val again = new Watched(PartialFunction.empty)
      again.askForMissing()
      again.asked.toSeq mustBe Nil
      again.pauses.toSeq mustBe Nil
    }

    "ask again an hour later for a picture that gave no size, if a page still has it" in {
      val later = LocalDateTime.now().plusMinutes(61)
      Seq(poster, gone).foreach(want(_, later.minusMinutes(5)))
      toAsk mustBe Nil                                // the hour itself has nobody asked again
      Seq(poster, gone).foreach(want(_, later))
      toAsk mustBe Seq(gone)                          // not the logo, which no page has asked for since
      new Watched({ case `gone` => svg(Size(300, 450)) }, later).askForMissing()
      drawn("Lost") mustBe Seq((gone, "300", "450"))
    }

    "ask again a month later for the others, and keep what is known if there is no answer then" in {
      val later = LocalDateTime.now().plusDays(PictureSize.AskAgainAfterDays + 1)
      Seq(poster, still).foreach(want(_, later))
      toAsk mustBe Seq(poster, still)
      known(poster) mustBe Some(Size(220, 326))       // and is drawn with it meanwhile
      new Watched({ case `poster` => svg(Size(200, 300)); case `still` => throw new IOException("no route") }, later).askForMissing()
      known(poster) mustBe Some(Size(200, 300))
      known(still) mustBe Some(Size(640, 360))
      toAsk mustBe Nil
    }

    // Wikimedia's server says so of Commons' files after some fifteen of them, and gives a
    // Wikipedia's own at the same moment.
    "leave one who says it is asked too often alone for as long as it says, and ask the others" in {
      val commons = (1 to 3).map(n => s"https://upload.wikimedia.org/wikipedia/commons/$n.jpg")
      val others = Seq("https://pictures.test/other.jpg", "https://upload.wikimedia.org/wikipedia/ko/1.jpg")
      (commons ++ others).foreach(want(_, LocalDateTime.now()))
      var isRefusing = true
      val service = new Watched({
        case url if url == commons(1) && isRefusing => throw new Crawler.TooManyRequests(url, Some(20.minutes))
        case _ => svg(Size(10, 20))
      })
      service.askForMissing()
      service.asked.toSeq mustBe Seq(others(0), commons(0), commons(1), others(1))
      service.pauses.toSeq mustBe Seq.fill(3)(ServicePictureSize.Pause)
      toAsk mustBe commons.drop(1)                    // a refusal is not kept as an answer

      isRefusing = false
      service.asked.clear()
      service.clock = service.clock.plusMinutes(19)
      service.askForMissing()
      service.asked.toSeq mustBe Nil
      service.clock = service.clock.plusMinutes(1)
      service.askForMissing()
      service.asked.toSeq mustBe commons.drop(1)
      (commons ++ others).map(known) mustBe Seq.fill(5)(Some(Size(10, 20)))
    }

    // Of the first 868 pictures six came to «Read timed out», five of them posters. One had begun to come.
    "leave it alone for a while of its own when it says less, or nothing, or does not answer in time" in {
      Seq[String => Throwable](
        new Crawler.TooManyRequests(_, Some(1.second)),
        new Crawler.TooManyRequests(_, None),
        _ => new SocketTimeoutException("Read timed out"),
        _ => new UncheckedIOException(new SocketTimeoutException("Read timed out")),
      ).zipWithIndex.foreach { case (said, n) =>
        val some = (1 to 2).map(m => s"https://busy$n.test/$m.jpg")
        some.foreach(want(_, LocalDateTime.now()))
        val service = new Watched({ case url => throw said(url) })
        service.askForMissing()
        service.clock = service.clock.plusSeconds(ServicePictureSize.LeftAlone.toSeconds - 1)
        service.askForMissing()
        service.asked.toSeq mustBe some.take(1)
        toAsk mustBe some
        new Watched({ case _ => svg(Size(10, 20)) }).askForMissing()
      }
    }

    "ask once more, and for more of it, a JPEG that has not come to its size in its beginning" in {
      val (long, short) = ("https://photoshop.test/long.jpg", "https://photoshop.test/short.jpg")
      // The poster of the harness, its size after five segments of 64KB. The other one ends in the third.
      val metadata = Array.fill(5)(Array[Byte](-1, -19, -1, -1) ++ Array.fill[Byte](65533)(0)).flatten
      val file = Array[Byte](-1, -40) ++ metadata ++ Array[Byte](-1, -64, 0, 11, 8, 1, 70, 0, -36, 1, 1, 17, 0)
      Seq(long, short).foreach(want(_, LocalDateTime.now()))
      val service = new Watched({ case `long` => file; case `short` => file.take(150000) })
      service.askForMissing()
      service.asked.toSeq mustBe Seq(long, long, short)
      service.pauses.toSeq mustBe Seq.fill(2)(ServicePictureSize.Pause)
      Seq(long, short).map(known) mustBe Seq(Some(Size(220, 326)), None)
      toAsk mustBe Nil
    }

    "take that for the answer when it goes on saying so, and not ask it for ever" in {
      val some = (1 to 2).map(n => s"https://closed.test/$n.jpg")
      some.foreach(want(_, LocalDateTime.now()))
      val service = new Watched({ case url => throw new Crawler.TooManyRequests(url, None) })
      def askAndWait(): Unit = { service.askForMissing(); service.clock = service.clock.plusSeconds(ServicePictureSize.LeftAlone.toSeconds) }
      (1 until ServicePictureSize.TimesUntilTaken).foreach(_ => askAndWait())
      toAsk mustBe some
      askAndWait()
      service.asked.toSeq mustBe Seq.fill(ServicePictureSize.TimesUntilTaken)(some(0))
      toAsk mustBe some.drop(1)
      (1 to ServicePictureSize.TimesUntilTaken).foreach(_ => askAndWait())
      toAsk mustBe Nil
      some.map(known) mustBe Seq(None, None)
    }

    "be told by the page-picture harness's pictures what the harness's film is drawn with" in {
      val html = drawnForHarness("film.html", "Harness", sections = ".HeadingWrapperHarness, .HeadingWrapperStory", text =
        s"""= Harness
           |A film, and what was thought of it.
           |
           |[[[#!Schema Movie
           |name	Harness
           |image	${webOfHarness}poster.png	${webOfHarness}dark-letters.svg	${webOfHarness}dark-letters-no-size.svg
           |director	Somebody
           |]]]
           |
           |[[[#!Schema Rating
           |ratingValue	8
           |]]]
           |
           |== Story
           |${"Somebody goes somewhere, and somebody else does not. " * 40}
           |""".stripMargin)
      // What the harness counts on, should the file be written again without anyone reading it.
      html must include("""poster.png" width="220" height="326"""")
      html must include("""dark-letters.svg" width="""")
      html must include("""dark-letters-no-size.svg" width="230" height="230"""")
      html must include("""data-edit-link="""")
    }

    // The last two are another picture by the time a reader comes, and none at all.
    "and what its text full of pictures is" in {
      val html = drawnForHarness("text.html", "Pictures", sections = ".HeadingWrapperPictures, .HeadingWrapperKept, .HeadingWrapperSince", instead = Map("replaced.png" -> "poster.png", "gone.png" -> "poster.png"), text =
        s"""= Pictures
           |== Kept
           |[[Image(${webOfHarness}poster.png)]]
           |
           |Under the first. Another [[Image(${webOfHarness}poster.png, 60)]] is in a line of words, and more words follow it.
           |
           |[[Image(${webOfHarness}wide-letters.svg.png, 50%)]]
           |
           |Under one half as wide as the page.
           |
           |[[[#!Table tsv 1
           |Name	Picture	Note
           |As wide as it is	[[Image(${webOfHarness}poster.png)]]	Beside it
           |Given a width	[[Image(${webOfHarness}poster.png, 80px)]]	Beside it
           |Given one in percent, in a column that is as wide as the picture	[[Image(${webOfHarness}wide-letters.svg.png, 50%)]]	Beside it
           |]]]
           |
           |Under a table.
           | * A list
           |  * [[Image(${webOfHarness}dark-letters.svg, 40)]]
           | * goes on
           |
           |[[Image(/public/img/screenshots/project.png)]]
           |
           |Under one of the wiki's own, wider than a phone.
           |== Since
           |[[Image(${webOfHarness}replaced.png)]]
           |
           |[[Image(${webOfHarness}gone.png)]]
           |""".stripMargin)
      "contain-intrinsic-size: ".r.findAllIn(html).size mustBe 10
      html must include("""src="/public/img/screenshots/project.png" """)
    }

    "ask the pictures a page draws into its text as well, and no others" in {
      val text =
        """Its own: [[Image(https://text.test/photo.png)]], a small one [[Image(//text.test/사진.png, 120)]]
          |and two that are attached to it: [[Attachment(a b.png/a b.2026-12-27T06-00-00.png)]] [[Attachment(gone.png/gone.2026-12-27T06-00-00.png)]]
          |
          |[[[#!Table tsv 1
          |Name	Picture
          |One	[[Image(https://text.test/in-a-cell.png, 50%)]]
          |]]]
          |
          |Written about: `[[Image(https://text.test/in-a-span.png)]]`
          |
          |[[[
          |[[Image(https://text.test/in-a-block.png)]]
          |]]]
          |
          |Nobody to ask: [[Image(/public/img/attachmentFallback.svg)]] [[Image(/assets/img/attachmentFallback.svg?v=1)]]
          |[[Image(/public/img/none.svg)]] [[Image(/public/../application.conf)]] [[Image(beside-the-page.png)]] [[Image]]
          |""".stripMargin
      save("Text", text)
      // An attachment goes by its key, since its address is signed anew for each reader.
      val (attached, lost) = ("Attachment/96/Text/a_b.png/a_b.2026-12-27T06-00-00.png", "Attachment/96/Text/gone.png/gone.2026-12-27T06-00-00.png")
      val (inCell, photo, small) = ("https://text.test/in-a-cell.png", "https://text.test/photo.png", "https://text.test/%EC%82%AC%EC%A7%84.png")
      toAsk mustBe Seq(attached, lost, small, inCell, photo)
      // One of the wiki's own files is known without asking, by whichever of its addresses it is drawn;
      // the last is what stands for a picture nobody named.
      val fallback = Some(Size(297, 210))
      val own = Seq(("/public/img/attachmentFallback.svg", "", fallback), ("/assets/img/attachmentFallback.svg", "", fallback),
        ("/public/img/none.svg", "", None), ("/public/../application.conf", "", None), ("beside-the-page.png", "", None), ("/assets/img/attachmentFallback.svg", "", fallback))
      def signed(key: String): String = s"https://test-bucket.s3.eu-west-1.amazonaws.com/$key"
      inText(view("Text")) mustBe Seq((photo, "", None), ("//text.test/사진.png", "120px", None), (signed(attached), "", None), (signed(lost), "", None), (inCell, "50%", None)) ++ own

      val service = new Watched({ case url if url.startsWith(signed(attached) + "?X-Amz-") => svg(Size(800, 600)); case `photo` => svg(Size(640, 480)); case `small` => svg(Size(300, 200)); case `inCell` => svg(Size(90, 30)) })
      val said = saidWhile(service)(service.askForMissing())
      service.asked.toSeq.map(_.takeWhile(_ != '?')) mustBe Seq(signed(attached), signed(lost), small, inCell, photo)
      // What signs an address is in no log, also when the answer is an exception, which names the address.
      said.map(_.split("\t").toSeq.take(2)) mustBe Seq(attached, lost, small, inCell, photo).map(Seq("PictureSize", _))
      said(1) must include("404")
      said.mkString must not include "X-Amz-"

      val told = Seq((photo, "", Some(Size(640, 480))), ("//text.test/사진.png", "120px", Some(Size(300, 200))),
        (signed(attached), "", Some(Size(800, 600))), (signed(lost), "", None), (inCell, "50%", Some(Size(90, 30)))) ++ own
      inText(view("Text")) mustBe told

      // In another page too, and in the preview of a text nobody has saved, which has nobody asked.
      save("Around", "Before it.\n\n[[Include(Text)]]\n")
      inText(view("Around")) mustBe told
      inText(preview("Text", text + "\n[[Image(https://text.test/new.png)]]\n")) mustBe told :+ (("https://text.test/new.png", "", None))
      toAsk mustBe Nil
    }

    "look up the pictures of a page's text once, wherever in it they are" in {
      val many = (101 to 105 + PictureSize.MaxAtATime).map(n => s"https://table.test/$n.png")
      // With words in it: a page of nothing but pictures is drawn once more, for words to describe it by.
      save("Table", s"Pictures. [[Image(${many.head})]]\n\n[[[#!Table tsv\n${many.tail.map(url => s"[[Image($url)]]").mkString("\n")}\n]]]\n")
      toAsk mustBe many.take(PictureSize.MaxAtATime)
      new Watched({ case _ => svg(Size(10, 20)) }).askForMissing()

      database.withConnection { implicit connection => SQL("SET QUERY_STATISTICS TRUE").execute() }
      inText(view("Table")).map(_._3) mustBe Seq.fill(PictureSize.MaxAtATime)(Some(Size(10, 20))) ++ Seq.fill(5)(None)
      database.withConnection { implicit connection =>
        SQL("SELECT SUM(EXECUTION_COUNT) FROM INFORMATION_SCHEMA.QUERY_STATISTICS WHERE SQL_STATEMENT LIKE 'SELECT url, width, height FROM PictureSize%'").as(anorm.SqlParser.scalar[java.math.BigDecimal].single).intValue mustBe 1
        SQL("SET QUERY_STATISTICS FALSE").execute()
      }
    }

    "look at no more than so many pictures of one page" in {
      val many = (101 to 105 + PictureSize.MaxAtATime).map(n => s"https://one-page.test/$n.jpg")
      save("Many", s"[[[#!Schema Thing\nimage\t${many.mkString("\t")}\n]]]\n")
      toAsk mustBe many.take(PictureSize.MaxAtATime)
      new Watched({ case _ => svg(Size(10, 20)) }).askForMissing()
      drawn("Many").map(_._2) mustBe Seq.fill(PictureSize.MaxAtATime)("10") ++ Seq.fill(5)("")
    }

    "ask no more than so many at a time" in {
      (1 to ServicePictureSize.MaxPerRun + 5).foreach(n => want(s"https://many.test/$n.jpg", LocalDateTime.now()))
      val service = new Watched({ case _ => svg(Size(10, 20)) })
      service.askForMissing()
      service.asked.size mustBe ServicePictureSize.MaxPerRun
      toAsk.size mustBe 5
    }
  }
}
