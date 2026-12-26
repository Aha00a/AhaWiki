package com.aha00a.logics.wikis.macros

import logics.PictureFile.Size
import logics.wikis.macros.PictureTag
import org.jsoup.Jsoup
import org.scalatest.freespec.AnyFreeSpec

/** The `<img>` of `[[Image]]` and `[[Attachment]]`: what keeps its place while the picture is on its
  * way, and that nothing of that is left once it has come or where a slide has a place for it.
  * test/manual/page-picture/ sees what a browser makes of it. */
class PictureTagSpec extends AnyFreeSpec {
  private val size = Some(Size(1600, 900))
  private def html(width: Option[String], size: Option[Size]): String = PictureTag.html("/a.png?x=1&y=2", "a \"b\"", width, size)

  "What follows the picture is its width" in {
    assert(PictureTag.parseArgument("a.png, 200px") === ("a.png", Some("200px")))
    assert(PictureTag.parseArgument("a.png, 50%") === ("a.png", Some("50%")))
    assert(PictureTag.parseArgument("a.png, 200") === ("a.png", Some("200px")))
    assert(PictureTag.parseArgument(" a.png ") === ("a.png", None))
    assert(PictureTag.parseArgument("a,1.png") === ("a,1.png", None))
  }

  "A picture" - {
    val fallback = """onerror="this.onerror=null;this.src='/assets/img/attachmentFallback.svg';""""

    "of no known size is drawn with no more than the width it was given" in {
      assert(html(None, None) === s"""<img src="/a.png?x=1&amp;y=2" alt="a &quot;b&quot;" $fallback/>""")
      assert(html(Some("120px"), None) === s"""<img src="/a.png?x=1&amp;y=2" alt="a &quot;b&quot;" $fallback style="width: 120px"/>""")
    }

    // `contain` until the picture has come, and `auto` for the file's own proportions after that.
    val place = "aspect-ratio: auto 1600 / 900; contain: size; contain-intrinsic-size: 1600px 900px"

    "of a known size has the browser told it, until the picture has come" in {
      assert(html(None, size) === s"""<img src="/a.png?x=1&amp;y=2" alt="a &quot;b&quot;" $fallback onload="this.style.contain=''" style="$place"/>""")
    }

    "has the width its author gave it as well" in {
      assert(html(Some("50%"), size) === s"""<img src="/a.png?x=1&amp;y=2" alt="a &quot;b&quot;" $fallback onload="this.style.contain=''" style="width: 50%; $place"/>""")
    }

    // By the attribute the stylesheet knows an <img> whose author gave it a height, and does not hold it to the page.
    "has no height attribute" in {
      for (width <- Seq(None, Some("120px"), Some("50%"))) assert(!html(width, size).contains(" height="))
    }
  }

  "Without its place" - {
    def withoutPlace(html: String): String = PictureTag.withoutPlace(Jsoup.parse(html).selectFirst("img")).outerHtml

    "it is as it is drawn when nobody knows its size" in {
      for (width <- Seq(None, Some("120px"), Some("50%")))
        assert(withoutPlace(html(width, size)) === Jsoup.parse(html(width, None)).selectFirst("img").outerHtml)
    }

    "it keeps what somebody else wrote" in {
      for (written <- Seq("""<img src="a.png" width="300">""", """<img src="a.png" onload="come()">""", """<img src="a.png" style="max-width: 10px; aspect-ratio: 1">"""))
        assert(withoutPlace(written) === written)
    }
  }
}
