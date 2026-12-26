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
import play.api.libs.json.JsValue
import play.api.test.FakeRequest
import play.api.test.Helpers._

import java.net.URLEncoder
import java.nio.charset.StandardCharsets

/** What a link's preview (/api/pagePreview) says of a `schema:` page. Nobody saves such a page: it
  * is made up from its name (logics.DefaultPageLogic), and until 2026-12-18 the preview knew only
  * saved pages and answered 404 for every one of them -- half the links of a film's page. The rows
  * are the ones a page's calculation writes (CalculatedSchemaOrg), written here by hand. A site of
  * its own, because the memory caches are shared by every spec in the JVM and keyed by site.
  *
  * And what it says of a saved page that has a #!Schema block: the page's own words, not its
  * infobox's.
  *
  * And what the editor is offered in such a block, which is read from the same rows. */
class SchemaPreviewSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {

  private val host = "schema-preview.test"
  private val writtenAsMarkup = "'''Bold''' [[Include(Hidden)]] <b>x</b>"

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(TestApplication.randomDbName("schema_preview")))
      .overrides(bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi))
      .build()

  override def beforeAll(): Unit = {
    super.beforeAll()
    app.injector.instanceOf[play.api.db.Database].withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        s"INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (74, 'SchemaPreview', 'SchemaPreview', '$host')",
        s"INSERT INTO SiteDomain (site, domain) VALUES (74, '$host')",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (74, '', 'All', '', 'All', 1)",
        // A film nobody but its owner may read. It is counted and named nowhere below.
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (74, 'Hidden', 'Exact', '', 'All', 0)",
        "INSERT INTO `User` (seq, nickname) VALUES (74, 'schemapreview')",
      ).foreach(sql => SQL(sql).execute())
      Seq("Parasite", "Mother", "Hidden", "Notes", "Saved").foreach { name =>
        SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (74, {name}, 1, NOW(), 74, '127.0.0.1', '', {content})")
          .on("name" -> name, "content" -> s"The text of $name.").execute()
        SQL("INSERT INTO PageMeta (site, name, revision, dateUpdated) VALUES (74, {name}, 1, NOW())").on("name" -> name).execute()
      }
      // Pages with an infobox, which is drawn over a page's text and is read first.
      Seq(
        "Film" -> "[[[#!Schema Movie\nname\tFilm\ndirector\tSomebody\n]]]\n= Film\nA family moves into a house. See https://example.com/a%20b for more.\n",
        "OnlyABox" -> "[[[#!Schema Person\nname\tKIM Aha\njobTitle\tWriter\n]]]\n",
        "NameAndBox" -> "= Name And Box\n[[[#!Schema Person\nname\tLEE Aha\njobTitle\tSinger\n]]]\n",
        // A year as aha00a.com has them: the links to the years around it, and its name.
        "2017" -> "[[NavigationYear]]\n= 2017\n",
        "TwoBoxes" -> "Before the boxes.\n[[[#!Schema Movie\nname\tTwoBoxes\n]]]\nBetween them.\n[[[#!Schema Rating\nratingValue\t9\n]]]\nAfter them.\n",
      ).foreach { case (name, content) =>
        SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (74, {name}, 1, NOW(), 74, '127.0.0.1', '', {content})")
          .on("name" -> name, "content" -> content).execute()
        SQL("INSERT INTO PageMeta (site, name, revision, dateUpdated) VALUES (74, {name}, 1, NOW())").on("name" -> name).execute()
      }
      // A page's class is a row with no property.
      // Notes is two things at once, an Article and a Poem. It is still one page.
      Seq(("Parasite", "Movie"), ("Mother", "Movie"), ("Hidden", "Movie"), ("Notes", "Article"), ("Notes", "Poem")).foreach { case (page, cls) =>
        SQL("INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (74, {page}, {cls}, '', {value})")
          .on("page" -> page, "cls" -> cls, "value" -> s"schema:$cls").execute()
      }
      Seq(
        ("Parasite", "Movie", "director", "봉준호"),
        ("Mother", "Movie", "director", "봉준호"),
        ("Hidden", "Movie", "director", "Nobody"),
        ("Parasite", "Movie", "inLanguage", "ko"),
        ("Notes", "Article", "inLanguage", "ko"),
        ("Notes", "Article", "author", writtenAsMarkup),
      ).foreach { case (page, cls, prop, value) =>
        SQL("INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (74, {page}, {cls}, {prop}, {value})")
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

  private def ask(name: String) =
    route(app, FakeRequest(GET, "/api/pagePreview/" + URLEncoder.encode(name, StandardCharsets.UTF_8).replace("+", "%20")).withHeaders("Host" -> host)).get

  private def preview(name: String): JsValue = {
    val answer = ask(name)
    status(answer) mustBe OK
    contentAsJson(answer)
  }

  private def said(name: String): String = (preview(name) \ "description").as[String]

  private def withPicture(name: String)(check: => Any): Unit = {
    def set(image: Option[String]): Unit = app.injector.instanceOf[play.api.db.Database].withConnection { implicit connection =>
      SQL("UPDATE PageMeta SET image = {image} WHERE site = 74 AND name = {name}").on("image" -> image, "name" -> name).execute()
    }
    set(Some(s"/public/$name.png"))
    try check finally set(None)
  }

  "The preview of a class" should {
    "say what schema.org says of it, and how many pages this wiki has of it" in {
      said("schema:Movie") mustBe "A movie. 2 page(s)."
    }

    "be named as its link is, with no revision, picture or colour" in {
      val movie = preview("schema:Movie")
      (movie \ "title").as[String] mustBe "schema:Movie"
      (movie \ "revision").as[Long] mustBe 0
      (movie \ "image").as[String] mustBe ""
      (movie \ "color").as[String] mustBe ""
    }

    "say only what it is when no page is one" in {
      said("schema:Book") mustBe "A book."
    }

    // Two films, and Notes, which is an Article and a Poem and one page.
    "count the pages of the classes under it, as its page does" in {
      said("schema:CreativeWork") must endWith (" 3 page(s).")
      said("schema:Thing") must endWith (" 3 page(s).")
      said("schema:Person") must not include ("page(s)")
    }

    // Its description is longer than a preview. It is cut short, and the count still follows it.
    "say the same of a class this wiki defines itself, and count its pages after a long description too" in {
      said("schema:Poem") must (startWith ("A poem. schema.org already has ShortStory") and endWith ("... 1 page(s)."))
      said("schema:Poem").length must be < 400
    }
  }

  "The preview of a property" should {
    "say what schema.org says of it, and how many pages have it, in whichever class" in {
      said("schema:inLanguage") must (startWith ("The language of the content") and endWith (" 2 page(s)."))
    }

    "read as text: a link in the description is its words, and a term in [[ ]] its name" in {
      val text = said("schema:inLanguage")
      text must include ("IETF BCP 47 standard")
      text must include ("See also availableLanguage")
      text must not include ("](")
      text must not include ("[[")
    }

    // schema.org puts code between three backticks, and two are this wiki's Copyable: the text
    // read «the Copied!! element», and the page showed a field holding a backtick and a word.
    "read code in a description as the code" in {
      said("schema:embedUrl") must include ("the information in the src element of an embed tag")
      said("schema:latitude") must startWith ("The latitude of a location. For example 37.42242 (WGS 84).")
    }
  }

  "The preview of a property in a class" should {
    "count its pages and name its values" in {
      said("schema:Movie:director") mustBe "2 page(s). 봉준호"
      said("schema:Article:inLanguage") mustBe "1 page(s). ko"
      said("schema:CreativeWork:inLanguage") mustBe "2 page(s). ko"
    }
  }

  "The preview of a value" should {
    "name the pages that have it, in one class or in every" in {
      said("schema:Movie:director:봉준호") mustBe "2 page(s). Mother, Parasite"
      said("schema:inLanguage:ko") mustBe "2 page(s). Notes, Parasite"
      said("schema:CreativeWork:inLanguage:ko") mustBe "2 page(s). Notes, Parasite"
      said("schema:CreativeWork:inLanguage:ko:director:봉준호") mustBe "1 page(s). Parasite"
    }

    "say so when no page has it" in {
      said("schema:Movie:director:Nobody") mustBe "No page has this value."
      said("schema:Movie:editor") mustBe "No page has this property."
      said("schema:Movie:editor:Somebody") mustBe "No page has this property."
    }

    "show a value as it was written, whatever it looks like" in {
      said("schema:Article:author") mustBe s"1 page(s). $writtenAsMarkup"
    }
  }

  "The preview of schema:Schema" should {
    "count the pages that say what they are, and the classes they are" in {
      said("schema:Schema") mustBe "3 page(s). Movie (2), Article (1), Poem (1)"
    }
  }

  "A page the reader may not read" should {
    "be counted and named in none of them" in {
      // Hidden is a Movie directed by Nobody: the third film, and the only page with that value.
      said("schema:director") must endWith (" 2 page(s).")
      said("schema:director:Nobody") mustBe "No page has this value."
      Seq("schema:Movie", "schema:director", "schema:Movie:director", "schema:Movie:director:Nobody", "schema:director:Nobody", "schema:Schema",
        "schema:CreativeWork", "schema:CreativeWork:director", "schema:CreativeWork:director:Nobody").foreach { name =>
        withClue(name) {
          said(name) must not include ("Hidden")
          said(name) must not include ("Nobody,")
        }
      }
    }
  }

  "The preview of a saved page" should {
    "be the page's own text" in {
      said("Saved") mustBe "The text of Saved."
      (preview("Saved") \ "revision").as[Long] mustBe 1
    }

    // Until 2026-12-18 it began with the infobox, which is drawn first: «Movie Name Film Director
    // Somebody», and the page's own words after it, if there was room left. And until 2026-12-27
    // with the page's name, which the card has over it.
    "begin with what the page says, not with what its infobox lists, nor with its name" in {
      said("Film") mustBe "A family moves into a house. See https://example.com/a b for more."
      said("TwoBoxes") mustBe "Before the boxes. Between them. After them."
    }

    "be the infobox when the page says nothing else but its name" in {
      said("OnlyABox") must (include ("KIM Aha") and include ("Writer"))
      said("NameAndBox") mustBe "Person Name LEE Aha Job Title Singer"
    }

    "be none when it has not even that, nor a picture" in {
      status(ask("2017")) mustBe NOT_FOUND
      withPicture("2017") { (preview("2017") \ "image").as[String] must endWith (s"$host/public/2017.png") }
    }
  }

  "The properties the editor offers" should {
    def offered(query: String): Seq[String] = {
      val answer = route(app, FakeRequest(GET, "/api/schemaPropertyNames" + query).withHeaders("Host" -> host)).get
      status(answer) mustBe OK
      contentAsJson(answer).as[Seq[String]]
    }

    "be those the class's pages have, then what the vocabulary gives the class, of the classes over it too" in {
      val movie = offered("?schemaClass=Movie")
      movie.take(2) mustBe Seq("director", "inLanguage")
      movie must contain allOf ("duration", "datePublished", "name")
      movie must not contain ("ratingValue")
      movie.distinct mustBe movie
    }

    // The block names them with a space between, and so does the address.
    "be those of every class a block names" in {
      offered("?schemaClass=Movie+Article&source=recommended") mustBe Seq("director", "inLanguage", "author")
      offered("?schemaClass=Movie+Article").take(3) mustBe Seq("director", "inLanguage", "author")
      offered("?schemaClass=Movie+Restaurant") must contain allOf ("servesCuisine", "duration")
    }

    "be, of the vocabulary alone, without what a page has, for who asks for that" in {
      offered("?schemaClass=OperatingSystem&source=recommended") mustBe Seq()
      offered("?schemaClass=OperatingSystem&source=class") must contain allOf ("softwareVersion", "author", "name")
    }

    "be every property there is, by name, when no class is named" in {
      Seq("", "?schemaClass=", "?schemaClass=+").foreach { query =>
        val all = offered(query)
        all must contain allOf ("ratingValue", "servesCuisine", "director")
        all mustBe all.sorted
      }
    }
  }

  "The preview" should {

    "have nothing to say of a term the vocabulary does not have, or of a name that is no page" in {
      status(ask("schema:NoSuchTerm")) mustBe NOT_FOUND
      status(ask("NoSuchPage")) mustBe NOT_FOUND
    }

    // A calendar and a list of every page open without having been saved, and have no few words
    // that say what is in them: the whole page would be drawn for a pointer passing over a link.
    "have nothing to say of a page made up from a date, or of one the engine ships" in {
      status(ask("2019")) mustBe NOT_FOUND
      status(ask("2019-05")) mustBe NOT_FOUND
      status(ask("TitleIndex")) mustBe NOT_FOUND
    }
  }
}
