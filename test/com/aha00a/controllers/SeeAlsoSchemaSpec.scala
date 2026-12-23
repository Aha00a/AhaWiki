package com.aha00a.controllers

import anorm.SQL
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import org.scalatest.BeforeAndAfterAll
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.test.FakeRequest
import play.api.test.Helpers._

/** The Schema list under a page's See Also: the pages whose #!Schema block names this page, each
  * with the property it names it by. It reads the rows the page calculation writes
  * (CalculatedSchemaOrg), so the spec writes those rows directly. A site of its own, because the
  * memory caches are shared by every spec in the JVM and keyed by site. */
class SeeAlsoSchemaSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {

  private val host = "see-also.test"

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(TestApplication.randomDbName("see_also")))
      .overrides(bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi))
      .build()

  override def beforeAll(): Unit = {
    super.beforeAll()
    app.injector.instanceOf[play.api.db.Database].withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        s"INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (92, 'SeeAlso', 'SeeAlso', '$host')",
        s"INSERT INTO SiteDomain (site, domain) VALUES (92, '$host')",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (92, '', 'All', '', 'All', 255)",
        "INSERT INTO `User` (seq, nickname) VALUES (92, 'seealso')",
      ).foreach(sql => SQL(sql).execute())
      // Calculated just now, as far as a view can tell, so a view does not calculate the page again
      // and replace the rows below with what its text gives (PageColorSpec has the story).
      Seq("Series", "FilmA", "FilmB", "Novel", "Director").foreach { name =>
        SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (92, {name}, 1, NOW(), 92, '127.0.0.1', '', {name})")
          .on("name" -> name).execute()
        SQL("INSERT INTO PageMeta (site, name, revision, dateUpdated) VALUES (92, {name}, 1, NOW())").on("name" -> name).execute()
      }
      Seq(
        ("FilmA", "Movie", "isPartOf", "Series"),
        ("FilmB", "Movie", "isPartOf", "Series"),
        ("Series", "MovieSeries", "name", "Series"),
        ("Series", "MovieSeries", "hasPart", "FilmA"),
        ("FilmA", "Movie", "isBasedOn", "Novel"),
        ("FilmA", "Movie", "director", "Director"),
      ).foreach { case (page, cls, prop, value) =>
        SQL("INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (92, {page}, {cls}, {prop}, {value})")
          .on("page" -> page, "cls" -> cls, "prop" -> prop, "value" -> value).execute()
      }
    }
    TestApplication.resetMemoryCaches()
    logics.AhaWikiCacheMemoryDomainSite.refresh()(app.injector.instanceOf[play.api.db.Database])
  }

  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    super.afterAll()
  }

  /** The page's See Also, as words: tags out, spaces collapsed. */
  private def seeAlso(page: String): String = {
    val result = route(app, FakeRequest(GET, s"/w/$page").withHeaders("Host" -> host)).get
    status(result) mustBe OK
    val html = contentAsString(result)
    val from = html.indexOf("See-Also-Generated")
    from must be >= 0
    html.substring(from).replaceAll("<[^>]+>", " ").replaceAll("&nbsp;", " ").replaceAll("\\s+", " ")
  }

  "The vocabulary's inverses" should {
    "pair a property with its name from the other end, both ways" in {
      logics.CalculatedSchemaOrg.inverseOf("isPartOf") mustBe Some("hasPart")
      logics.CalculatedSchemaOrg.inverseOf("hasPart") mustBe Some("isPartOf")
      logics.CalculatedSchemaOrg.inverseOf("about") mustBe Some("subjectOf")
      logics.CalculatedSchemaOrg.inverseOf("memberOf") mustBe Some("member")
      logics.CalculatedSchemaOrg.inverseOf("director") mustBe None
      logics.CalculatedSchemaOrg.inverseOf("isBasedOn") mustBe None
    }

    "pair only properties the vocabulary keeps, each with one that names it back" in {
      val inverses = logics.CalculatedSchemaOrg.mapInverseOf
      inverses.keys.filterNot(logics.CalculatedSchemaOrg.mapProperty.isDefinedAt).toSeq mustBe Seq()
      inverses.filterNot { case (a, b) => inverses.get(b).contains(a) }.toSeq mustBe Seq()
    }
  }

  "See Also's Schema list" should {
    // Until 2026-12-24 every line was `<property> of <page>`, and a series read `isPartOf of FilmA`.
    "name a page that points here by the property's name from here, where schema.org gives one" in {
      val series = seeAlso("Series")
      series must include("hasPart FilmA")
      series must include("hasPart FilmB")
      series must not include "isPartOf of"
      seeAlso("FilmA") must include("isPartOf Series")
      seeAlso("FilmA") must not include "hasPart of"
    }

    "keep `of` for a property schema.org gives no other name" in {
      seeAlso("Director") must include("director of FilmA")
      seeAlso("Novel") must include("isBasedOn of FilmA")
    }

    // Until 2026-12-24 a page whose block names itself -- most do, in `name` -- listed itself here.
    "leave out the page itself" in {
      seeAlso("Series") must not include "name of Series"
    }
  }
}
