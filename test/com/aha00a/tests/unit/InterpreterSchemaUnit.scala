package com.aha00a.tests.unit

import com.aha00a.tests.TestUtil
import io.circe.Json
import logics.wikis.interpreters.InterpreterSchema
import logics.wikis.interpreters.InterpreterSchema.ParseResult
import com.aha00a.tests.provider.EmptyContextWikiPage
import com.aha00a.tests.provider.RealContextWikiPage
import logics.wikis.interpreters.InterpreterSchema.ParseResult
import models.ContextWikiPage
import models.PageContent


object InterpreterSchemaUnit {
  def run(testUtil: TestUtil): Unit = {
    import testUtil.assertEquals

    assertEquals(InterpreterSchema.name, "Schema")
    // `#!schema` reaches this interpreter too. It threw, failing the page with a 500, until 2026-09-12.
    assertEquals(InterpreterSchema.createPageContent("#!schema Person\nname\tAha00a").interpreter, Some("schema"))

    assertEquals(
      InterpreterSchema.expandAddress("서울특별시 마포구 망원동 999-999"),
      Seq(
        Seq("서울특별시"),
        Seq("서울특별시", "마포구"),
        Seq("서울특별시", "마포구", "망원동"),
        Seq("서울특별시", "마포구", "망원동", "999-999"),
      )
    )

    // Where a work is set and where it was shot: one row when they hold the same places, in any
    // order; two when they do not, or when another line comes between them.
    {
      import InterpreterSchema.DisplayField
      assertEquals(
        InterpreterSchema.mergeFieldsForDisplay(Seq(
          Seq("contentLocation", "KR", "PH"),
          Seq("locationCreated", "PH", "KR"),
        )),
        Seq(DisplayField("contentLocation", Seq("KR", "PH"), Some("locationCreated"), Seq("PH", "KR"), same = true))
      )
      assertEquals(
        InterpreterSchema.mergeFieldsForDisplay(Seq(
          Seq("contentLocation", "Washington, D.C."),
          Seq("locationCreated", "Baltimore, Maryland", "Joppa, Maryland"),
        )),
        Seq(
          DisplayField("contentLocation", Seq("Washington, D.C.")),
          DisplayField("locationCreated", Seq("Baltimore, Maryland", "Joppa, Maryland")),
        )
      )
      assertEquals(
        InterpreterSchema.mergeFieldsForDisplay(Seq(
          Seq("contentLocation", "Tokyo"),
          Seq("name", "Change"),
          Seq("locationCreated", "Tokyo"),
        )).map(_.same),
        Seq(false, false, false)
      )
    }

    assertEquals(
      InterpreterSchema.mergeFields(Seq(
        Seq("name", "Aha00a"),
      )),
      Seq(
        Seq("name", "Aha00a"),
      )
    )

    assertEquals(
      InterpreterSchema.mergeFields(Seq(
        Seq("name", "Aha00a"),
        Seq("startDate", "1982-10-23"),
        Seq("endDate", "2099-10-23"),
        Seq("location", "Seoul"),
        Seq("actor", "Actor1", "Actor2", "Actor3Alone"),
        Seq("character", "Character1", "Character2"),
        Seq("location", "do not merge"),
        Seq("actor", "Actor1", "Actor2", "Actor3Alone"),
        Seq("location", "do not merge"),
        Seq("character", "Character1", "Character2"),
        Seq("location", "do not merge"),
        Seq("startDate", "A", "B"),
        Seq("endDate", "C", "D", "E"),
        Seq("location", "do not merge"),
      )),
      Seq(
        Seq("name", "Aha00a"),
        Seq("startDate endDate", "1982-10-23", "2099-10-23"),
        Seq("location", "Seoul"),
        Seq("actor character", "Actor1", "Character1", "Actor2", "Character2", "Actor3Alone", ""),
        Seq("location", "do not merge"),
        Seq("actor", "Actor1", "Actor2", "Actor3Alone"),
        Seq("location", "do not merge"),
        Seq("character", "Character1", "Character2"),
        Seq("location", "do not merge"),
        Seq("startDate endDate", "A", "C", "B", "D", "", "E"),
        Seq("location", "do not merge"),
      )
    )


    {
      val parseResult = ParseResult(
        "Person",
        Seq(
          Seq("name", "Aha00a"),
          Seq("sameAs", "github.com/aha00a"),
          Seq("sameAs", "https://x.com/aha00a"),
        )
      )

      val json = InterpreterSchema.toJsonLdObject(parseResult).get

      assertEquals((json \ "@type").as[String], ("Person"))
      assertEquals((json \ "name").as[String], ("Aha00a"))
      assertEquals((json \ "sameAs").as[Seq[String]], (Seq("https://github.com/aha00a", "https://x.com/aha00a")))
    }

    {
      val parseResult = ParseResult(
        "Person",
        Seq(
          Seq("image", "/public/img/profile.png"),
          Seq("sameAs", "//x.com/aha00a"),
          Seq("sameAs", "x.com/aha00a"),
          Seq("sameAs", "x.com/aha00a"),
        )
      )

      val json = InterpreterSchema.toJsonLdObject(
        parseResult = parseResult,
        baseUrl = Some("https://example.com"),
        pageUrl = Some("https://example.com/w/Aha00a"),
        pageName = Some("Aha00a"),
      ).get

      assertEquals((json \ "image").as[String], ("https://example.com/public/img/profile.png"))
//      assertEquals((json \ "sameAs").as[Seq[String]], (Seq("https://x.com/aha00a")))
      assertEquals((json \ "@id").as[String], ("https://example.com/w/Aha00a"))
      assertEquals((json \ "url").as[String], ("https://example.com/w/Aha00a"))
      assertEquals((json \ "mainEntityOfPage").as[String], ("https://example.com/w/Aha00a"))
      assertEquals((json \ "name").as[String], ("Aha00a"))
      assertEquals((json \ "inLanguage").toOption, None)
    }

    {
      // inLanguage is the work's language, not the page's: nothing is written unless the page says it.
      val json = InterpreterSchema.toJsonLdObject(ParseResult("Movie", Seq(Seq("name", "무빙")))).get
      assertEquals((json \ "inLanguage").toOption, None)
      val written = InterpreterSchema.toJsonLdObject(ParseResult("Movie", Seq(Seq("inLanguage", "ja")))).get
      assertEquals((written \ "inLanguage").as[String], "ja")
    }

    // A Rating block is a Review of the page's thing, out of 10 unless it says otherwise. It used to
    // take the work's own @id, so the work read as a Rating too, and had no bestRating (schema.org: 5).
    {
      import logics.wikis.PageRating
      val rating = ParseResult("Rating", Seq(Seq("ratingValue", "9.0")))
      assertEquals(PageRating.isRating(rating), true)
      assertEquals(PageRating.isRating(ParseResult("AggregateRating", Seq(Seq("ratingValue", "9.0")))), false)

      val review = PageRating.toReviewJsonLd(rating, Some("https://example.com/w/The%20Blacklist"), Some("example.com")).get
      assertEquals((review \ "@type").as[String], "Review")
      assertEquals((review \ "@id").as[String], "https://example.com/w/The%20Blacklist#review")
      assertEquals((review \ "itemReviewed" \ "@id").as[String], "https://example.com/w/The%20Blacklist")
      assertEquals((review \ "author" \ "@id").as[String], logics.wikis.JsonLdId.organization("example.com"))
      assertEquals((review \ "reviewRating" \ "@type").as[String], "Rating")
      assertEquals((review \ "reviewRating" \ "ratingValue").as[String], "9.0")
      assertEquals((review \ "reviewRating" \ "bestRating").as[String], "10")
      assertEquals((review \ "reviewRating" \ "@id").toOption, None)
      assertEquals((review \ "reviewRating" \ "name").toOption, None)

      val outOfFive = PageRating.toReviewJsonLd(ParseResult("Rating", Seq(Seq("ratingValue", "4"), Seq("bestRating", "5"))), None, None).get
      assertEquals((outOfFive \ "reviewRating" \ "bestRating").as[String], "5")
      assertEquals((outOfFive \ "itemReviewed").toOption, None)

      // The block's reviewBody is the Review's words, not its Rating's (2026-12-22).
      val commented = PageRating.toReviewJsonLd(ParseResult("Rating", Seq(Seq("ratingValue", "6.0"), Seq("reviewBody", "점점 맛이 없어져간다"))), None, None).get
      assertEquals((commented \ "reviewBody").as[String], "점점 맛이 없어져간다")
      assertEquals((commented \ "reviewRating" \ "reviewBody").toOption, None)
      assertEquals((commented \ "reviewRating" \ "ratingValue").as[String], "6.0")
      // A review whose rating was taken out where it is shown has words and no Rating.
      val unrated = PageRating.toReviewJsonLd(ParseResult("Rating", Seq(Seq("reviewBody", "점점 맛이 없어져간다"))), None, None).get
      assertEquals((unrated \ "reviewBody").as[String], "점점 맛이 없어져간다")
      assertEquals((unrated \ "reviewRating").toOption, None)
    }

    {
      val parseResult = ParseResult(
        "Organization",
        Seq(
          Seq("address", "1600 Amphitheatre Parkway"),
          Seq("location", "Mountain View HQ"),
          Seq("geo", "37.422,-122.084"),
          Seq("foundingLocation", "Seoul"),
        )
      )

      val json = InterpreterSchema.toJsonLdObject(parseResult).get

      assertEquals((json \ "address" \ "@type").as[String], ("PostalAddress"))
      assertEquals((json \ "address" \ "streetAddress").as[String], ("1600 Amphitheatre Parkway"))
      assertEquals((json \ "location" \ "@type").as[String], ("Place"))
      assertEquals((json \ "location" \ "name").as[String], ("Mountain View HQ"))
      assertEquals((json \ "geo" \ "@type").as[String], ("GeoCoordinates"))
      assertEquals((json \ "geo" \ "latitude").as[String], ("37.422"))
      assertEquals((json \ "geo" \ "longitude").as[String], ("-122.084"))
      assertEquals((json \ "foundingLocation" \ "@type").as[String], ("Place"))
      assertEquals((json \ "foundingLocation" \ "name").as[String], ("Seoul"))
    }

    {
      val parseResult = ParseResult(
        "Movie",
        Seq(
          Seq("image", "[[Attachment(clipboard/clipboard.2026-05-19T15-06-57.png)]]"),
        )
      )

      val json = InterpreterSchema.toJsonLdObject(
        parseResult = parseResult,
        baseUrl = Some("https://example.com")
      ).get

      assertEquals((json \ "image").as[String], ("[[Attachment(clipboard/clipboard.2026-05-19T15-06-57.png)]]"))
    }

    assertEquals(InterpreterSchema.toJsonLdObject(ParseResult("", Seq(Seq("name", "Aha00a")))), None)

    // A block may name more than one class. Six pages -- Git, bash, ncdu and the rest -- describe
    // a program together with the source it is built from, and only the first name was read, so
    // codeRepository and programmingLanguage sat on a SoftwareApplication that does not define
    // them. Both names are kept now.
    {
      val parseResult = InterpreterSchema.parse(PageContent("#!Schema SoftwareApplication SoftwareSourceCode\nname\tGit\nprogrammingLanguage\tC"))

      assertEquals(parseResult.schemaClasses, Seq("SoftwareApplication", "SoftwareSourceCode"))
      assertEquals(parseResult.typeofValue, "SoftwareApplication SoftwareSourceCode")

      // JSON-LD takes @type as an array when there are several.
      val json = InterpreterSchema.toJsonLdObject(parseResult).get
      assertEquals((json \ "@type").as[Seq[String]], Seq("SoftwareApplication", "SoftwareSourceCode"))
      assertEquals((json \ "programmingLanguage").as[String], "C")
    }

    // One class still writes a bare string, so nothing already published changes shape.
    {
      val parseResult = InterpreterSchema.parse(PageContent("#!Schema Person\nname\tAha00a"))
      assertEquals(parseResult.schemaClasses, Seq("Person"))
      assertEquals((InterpreterSchema.toJsonLdObject(parseResult).get \ "@type").as[String], "Person")
    }

    // ParseResult("A B", ...) means the same as naming them separately, so callers holding one
    // string keep working.
    assertEquals(ParseResult("Movie TVSeries", Seq.empty).schemaClasses, Seq("Movie", "TVSeries"))
    assertEquals(ParseResult("", Seq.empty).schemaClasses, Seq.empty)
    assertEquals(ParseResult("", Seq.empty).hasClass, false)
  }
}
