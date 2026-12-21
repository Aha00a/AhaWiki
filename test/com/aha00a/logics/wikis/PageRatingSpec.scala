package com.aha00a.logics.wikis

import logics.wikis.PageRating
import logics.wikis.PageRating.Rated
import org.scalatest.freespec.AnyFreeSpec

/**
 * What setting a rating from a list does to a page's text (`PageRating.rate`).
 *
 * The text is a person's, and the rating is one line of it. Everything else has to come back as it
 * was: the other blocks, the words under them, the line endings.
 */
class PageRatingSpec extends AnyFreeSpec {
  private val movie =
    """= Film
      |[[[#!Schema Movie
      |name	Film
      |director	Someone
      |]]]
      |Seen once. --[2026-12-18]
      |""".stripMargin

  private val rated =
    """= Film
      |[[[#!Schema Movie
      |name	Film
      |director	Someone
      |]]]
      |[[[#!Schema Rating
      |ratingValue	9.0
      |]]]
      |Seen once. --[2026-12-18]
      |""".stripMargin

  private def text(result: Either[String, Rated]): String = result.fold(reason => fail(reason), _.text)

  "a page with no rating gets a Rating block under its first #!Schema block" in {
    assert(PageRating.rate(movie, "9") === Right(Rated(rated, Some("9.0"))))
  }

  "a page with a rating has the one line changed" in {
    assert(text(PageRating.rate(rated, "7.5")) === rated.replace("ratingValue\t9.0", "ratingValue\t7.5"))
  }

  "the same rating again changes nothing" in {
    assert(PageRating.rate(rated, "9") === Right(Rated(rated, Some("9.0"))))
    assert(PageRating.rate(rated, " 9.0 ") === Right(Rated(rated, Some("9.0"))))
  }

  "an empty rating takes the block out, and is nothing to a page with none" in {
    assert(PageRating.rate(rated, "") === Right(Rated(movie, None)))
    assert(PageRating.rate(movie, "  ") === Right(Rated(movie, None)))
  }

  "an empty rating keeps a block that holds a review, without the rating's line" in {
    val reviewed = rated.replace("ratingValue\t9.0\n", "ratingValue\t9.0\nreviewBody\tWorth a second look\n")
    assert(PageRating.rate(reviewed, "") === Right(Rated(reviewed.replace("ratingValue\t9.0\n", ""), None)))
    assert(text(PageRating.rate(reviewed.replace("ratingValue\t9.0\n", ""), "7")) === reviewed.replace("ratingValue\t9.0\nreviewBody\tWorth a second look\n", "reviewBody\tWorth a second look\nratingValue\t7.0\n"))
  }

  "the rest of a Rating block is kept" in {
    val withBest = rated.replace("ratingValue\t9.0", "# out of five\nbestRating\t5\nratingValue\t4.0")
    assert(text(PageRating.rate(withBest, "3.5")) === withBest.replace("ratingValue\t4.0", "ratingValue\t3.5"))
  }

  "a Rating block without the line gets it" in {
    val empty = rated.replace("ratingValue\t9.0\n", "")
    assert(text(PageRating.rate(empty, "8")) === rated.replace("9.0", "8.0"))
  }

  "what is not a rating is refused, and says why" - {
    "not a number, or more exact than one decimal" in {
      Seq("good", "9.25", "-1", "1e1", "9,5").foreach(v => assert(PageRating.rate(movie, v).isLeft, v))
    }

    "more than the most the block allows -- 10 when it does not say" in {
      assert(PageRating.rate(movie, "10") === Right(Rated(rated.replace("9.0", "10.0"), Some("10.0"))))
      assert(PageRating.rate(movie, "10.5").isLeft)
      val outOfFive = rated.replace("ratingValue\t9.0", "bestRating\t5\nratingValue\t4.0")
      assert(PageRating.rate(outOfFive, "5").isRight)
      assert(PageRating.rate(outOfFive, "6").isLeft)
    }

    "a page with no #!Schema block has nothing for a rating to be about" in {
      assert(PageRating.rate("= Notes\njust words\n", "9").isLeft)
      // Taking a rating out of such a page is nothing, not a mistake.
      assert(PageRating.rate("= Notes\njust words\n", "") === Right(Rated("= Notes\njust words\n", None)))
    }
  }

  "a block is what the page draws as one" - {
    "a Rating block shown as an example is not the page's rating" in {
      val shown = movie + "`[[[#!Schema Rating ratingValue 1.0]]]` is how one is written.\n"
      assert(text(PageRating.rate(shown, "9")) === rated + "`[[[#!Schema Rating ratingValue 1.0]]]` is how one is written.\n")
    }

    "a Rating block is found whatever the case of its #! line, and after a tab" in {
      val lower = rated.replace("[[[#!Schema Rating", "[[[#!schema\tRating")
      assert(text(PageRating.rate(lower, "8")) === lower.replace("9.0", "8.0"))
    }

    "an AggregateRating is not the site's own rating" in {
      val aggregate = movie.replace("Seen once.", "[[[#!Schema AggregateRating\nratingValue\t4.2\n]]]\nSeen once.")
      val result = text(PageRating.rate(aggregate, "9"))
      assert(result.contains("[[[#!Schema Rating\nratingValue\t9.0\n]]]"))
      assert(result.contains("[[[#!Schema AggregateRating\nratingValue\t4.2\n]]]"))
    }

    "a Rating block written within a line is left to the editor" in {
      val inline = movie + "[[[#!Schema Rating\nratingValue\t9.0]]] and words after it\n"
      assert(PageRating.rate(inline, "8").isLeft)
      assert(PageRating.rate(inline, "").isLeft)
    }
  }

  "line endings stay as they were" - {
    "CRLF" in {
      val crlf = movie.replace("\n", "\r\n")
      assert(text(PageRating.rate(crlf, "9")) === rated.replace("\n", "\r\n"))
      assert(text(PageRating.rate(rated.replace("\n", "\r\n"), "")) === crlf)
    }

    "a page that ends on its block, with no line break after it" in {
      val bare = "[[[#!Schema Movie\nname\tFilm\n]]]"
      assert(text(PageRating.rate(bare, "9")) === bare + "\n[[[#!Schema Rating\nratingValue\t9.0\n]]]")
    }
  }

  "the directives at the top of a page do not move the lines" in {
    val guarded = "#!read all\n#!write owner@example.com\n" + movie
    assert(text(PageRating.rate(guarded, "9")) === "#!read all\n#!write owner@example.com\n" + rated)
  }
}
