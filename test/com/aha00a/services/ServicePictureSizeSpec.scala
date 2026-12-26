package com.aha00a.services

import anorm.SQL
import com.aha00a.tests.HarnessFixture
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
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
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.db.Database
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.test.FakeRequest
import play.api.test.Helpers._
import services.ServicePageCalculator
import services.ServicePictureSize

import java.io.IOException
import java.nio.file.Files
import java.nio.file.Paths
import java.time.LocalDateTime
import scala.collection.mutable.ArrayBuffer
import scala.concurrent.duration.FiniteDuration
import scala.jdk.CollectionConverters._

/** How a page comes to say how large its `#!Schema` pictures are: calculating it has them asked
  * about, the service asks -- the web stood in for here -- and the block is drawn with what it was
  * told. A site of its own, because the memory caches are shared by every spec in the JVM. */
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
    // Pictures of the wiki's own, a name too long to keep, and one that is only written about.
    "Others" -> s"[[[#!Schema Thing\nimage\t[[Attachment(x.png)]]\t/public/img/favicon.svg\nlogo\t$tooLong\n]]]\n`image\thttps://pictures.test/mentioned.jpg`\nhttps://pictures.test/linked.jpg\n",
  )

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(TestApplication.randomDbName("picture_size")))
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
  private def pictures(name: String): Seq[Element] = view(name).select(".InterpreterSchema .schemaFieldImage img").asScala.toSeq
  private def drawn(name: String): Seq[(String, String, String)] = pictures(name).map(img => (img.attr("src"), img.attr("width"), img.attr("height")))

  private def svg(size: Size): Array[Byte] = s"""<svg width="${size.width}" height="${size.height}"/>""".getBytes("UTF-8")

  // The service with the web and the clock stood in for. What the web says is by the address.
  private class Watched(answers: PartialFunction[String, Array[Byte]], clock: LocalDateTime = LocalDateTime.now()) extends ServicePictureSize(database) {
    val asked = ArrayBuffer[String]()
    val pauses = ArrayBuffer[FiniteDuration]()
    override protected def head(url: String): Array[Byte] = { asked += url; answers.applyOrElse(url, (_: String) => throw new HttpStatusException("gone", 404, url)) }
    override protected def pause(duration: FiniteDuration): Unit = pauses += duration
    override protected def now(): LocalDateTime = clock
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
      val service = new Watched({ case `poster` => svg(Size(220, 326)); case `still` => svg(Size(640, 360)); case `logo` => "<svg viewBox='0 0 1 1'/>".getBytes })
      service.askForMissing()
      service.asked.toSeq mustBe Seq(logo, gone, poster, still)
      service.pauses.toSeq mustBe Seq.fill(3)(ServicePictureSize.Pause)
      drawn("Film") mustBe Seq((poster, "220", "326"), (still, "640", "360"))
      // A file that names no size, and one that is not there.
      drawn("Program") mustBe Seq((logo, "", ""))
      drawn("Lost") mustBe Seq((gone, "", ""))

      // Each has answered, whatever it was. A page read again that day asks nobody.
      pages.foreach { case (name, _) => calculate(name) }
      val again = new Watched(PartialFunction.empty)
      again.askForMissing()
      again.asked.toSeq mustBe Nil
      again.pauses.toSeq mustBe Nil
    }

    "ask again a day later for a picture that gave no size, if a page still has it" in {
      val tomorrow = LocalDateTime.now().plusHours(25)
      toAsk mustBe Nil                                // the day itself has nobody asked again
      Seq(poster, gone).foreach(want(_, tomorrow))
      toAsk mustBe Seq(gone)                          // not the logo, which no page has asked for since
      new Watched({ case `gone` => svg(Size(300, 450)) }, tomorrow).askForMissing()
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

    // Wikimedia tells the server so now and then at any pace, and answers a moment later.
    "ask a picture again after a longer pause when its server says it is asked too often" in {
      val some = (1 to 3).map(n => s"https://busy.test/$n.jpg")
      some.foreach(want(_, LocalDateTime.now()))
      var refusals = ServicePictureSize.TimesWhenRefused - 1
      val service = new Watched({
        case url if url.endsWith("/2.jpg") && refusals > 0 => refusals -= 1; throw new HttpStatusException("too many", 429, url)
        case _ => svg(Size(10, 20))
      })
      service.askForMissing()
      service.asked.toSeq mustBe Seq(some(0), some(1), some(1), some(1), some(2))
      service.pauses.toSeq mustBe Seq(ServicePictureSize.Pause, ServicePictureSize.PauseWhenRefused, ServicePictureSize.PauseWhenRefused, ServicePictureSize.Pause)
      some.map(known) mustBe Seq.fill(3)(Some(Size(10, 20)))
    }

    "stop for that time when it goes on saying so, and go on with the others the next" in {
      val some = (1 to 4).map(n => s"https://closed.test/$n.jpg")
      some.foreach(want(_, LocalDateTime.now()))
      val told = new Watched({ case url if url.endsWith("/2.jpg") => throw new HttpStatusException("too many", 429, url); case _ => svg(Size(10, 20)) })
      told.askForMissing()
      told.asked.toSeq mustBe some.take(1) ++ Seq.fill(ServicePictureSize.TimesWhenRefused)(some(1))
      val next = new Watched({ case _ => svg(Size(10, 20)) })
      next.askForMissing()
      next.asked.toSeq mustBe some.drop(2)
      some.map(known) mustBe Seq(Some(Size(10, 20)), None, Some(Size(10, 20)), Some(Size(10, 20)))
    }

    // The harness has no server to ask: its page is a file beside it, and its two pictures are the
    // ones asked here, a poster and a logo.
    "be told by the page-picture harness's pictures what the harness's film is drawn with" in {
      val directory = Paths.get("test", "manual", "page-picture")
      val web = "https://pictures.test/film/"
      save("Harness",
        s"""= Harness
           |A film, and what was thought of it.
           |
           |[[[#!Schema Movie
           |name	Harness
           |image	${web}poster.png	${web}dark-letters.svg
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
      new Watched({ case url if url.startsWith(web) => Files.readAllBytes(directory.resolve(url.stripPrefix(web))) }).askForMissing()

      val page = view("Harness")
      page.outputSettings.prettyPrint(false)
      val html = page.select(".HeadingWrapperHarness, .HeadingWrapperStory").asScala.map(_.outerHtml).mkString("", "\n", "\n")
      withClue(HarnessFixture.writeAgain(this)) {
        html mustBe HarnessFixture.read(directory.resolve("film.html"), html)
      }
      // What the harness counts on, should the file be written again without anyone reading it.
      html must include("""poster.png" width="220" height="326"""")
      html must include("""dark-letters.svg" width="""")
      html must include("""data-edit-link="""")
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
