package com.aha00a.logics.wikis.interpreters

import com.aha00a.tests.provider.EmptyContextWikiPage
import logics.wikis.RenderingMode
import logics.wikis.interpreters.ahaMark.AhaMarkLink
import models.ContextWikiPage
import org.scalatest.freespec.AnyFreeSpec

/** Where a page link's page name ends, and the address that name is drawn with. */
class AhaMarkLinkSpec extends AnyFreeSpec with EmptyContextWikiPage {
  private implicit val context: ContextWikiPage = new ContextWikiPage(Seq("Elsewhere"), RenderingMode.Normal)

  "the page name" - {
    "is the whole link when nothing follows it" in {
      assert(AhaMarkLink.splitSuffix("FrontPage") === ("FrontPage", ""))
    }

    "stops at an anchor" in {
      assert(AhaMarkLink.splitSuffix("Page#section") === ("Page", "#section"))
    }

    "stops at a query" in {
      assert(AhaMarkLink.splitSuffix("Page?revision=3") === ("Page", "?revision=3"))
      assert(AhaMarkLink.splitSuffix("Page?revision=3#section") === ("Page", "?revision=3#section"))
    }

    "keeps a ? that does not start a query" in {
      assert(AhaMarkLink.splitSuffix("What If...?: Season One") === ("What If...?: Season One", ""))
      assert(AhaMarkLink.splitSuffix("What If...?#Cast") === ("What If...?", "#Cast"))
    }
  }

  "a ? in the name" - {
    val pages = Set("What If...?: Season One")

    "is escaped in the address, so the browser does not read the rest as a query" in {
      val html = AhaMarkLink("What If...?: Season One").toHtmlString(pages)

      assert(html.contains("""href="/w/What%20If...%3F:%20Season%20One""""))
    }

    "finds the page, so the link is not drawn as missing" in {
      val html = AhaMarkLink("What If...?: Season One").toHtmlString(pages)

      assert(!html.contains("missing"))
    }
  }

  // What a link holds is a page's name, and the page's address is spelt from it as everywhere else
  // (PageNameUrl). Until 2026-12-25 the name went out as written. A client that asks for an address
  // as it finds it -- one of the ways Meta's crawlers fetch -- sent its Korean as it was and was
  // refused with 400; and the name as written was a second address for the page beside the
  // canonical one, which escaped the colon.
  "an address inside the wiki" - {
    val pages = Set("화려한 휴가")

    "is asked for with its letters outside ASCII and its spaces escaped" in {
      assert(AhaMarkLink("화려한 휴가").toHtmlString(pages).contains("""href="/w/%ED%99%94%EB%A0%A4%ED%95%9C%20%ED%9C%B4%EA%B0%80""""))
    }

    "is shown as it was written, and found" in {
      val html = AhaMarkLink("화려한 휴가").toHtmlString(pages)

      assert(html.contains(">화려한 휴가</a>"))
      assert(!html.contains("missing"))
    }

    "keeps a colon and a comma as written, as the page's one address does" in {
      assert(AhaMarkLink("schema:Movie:about:론스타 게이트").toHtmlString().contains("""href="/w/schema:Movie:about:%EB%A1%A0%EC%8A%A4%ED%83%80%20%EA%B2%8C%EC%9D%B4%ED%8A%B8""""))
      assert(AhaMarkLink("달마야, 서울 가자").toHtmlString().contains("""href="/w/%EB%8B%AC%EB%A7%88%EC%95%BC,%20%EC%84%9C%EC%9A%B8%20%EA%B0%80%EC%9E%90""""))
    }

    // Written as the name, each of these went to another page or to none: a browser drops a # at
    // the end, reads a % as the start of an escape, and the server read `A%20B` as «A B».
    "goes to the page of that name, whatever marks the name holds" in {
      assert(AhaMarkLink("C#").toHtmlString(Set("C#")).contains("""href="/w/C%23""""))
      assert(AhaMarkLink("100%").toHtmlString(Set("100%")).contains("""href="/w/100%25""""))
      assert(AhaMarkLink("A%20B").toHtmlString(Set("A%20B")).contains("""href="/w/A%2520B""""))
      assert(AhaMarkLink("Deadpool & Wolverine").toHtmlString().contains("""href="/w/Deadpool%20%26%20Wolverine""""))
      assert(AhaMarkLink("C++").toHtmlString().contains("""href="/w/C%2B%2B""""))
    }

    "is the address every other link to the page has" in {
      Seq("schema:Movie", "Avengers: Endgame", "화려한 휴가", "What If...?: Season One", "Benjamin \"Ben\" Whittaker", "a<b").foreach { name =>
        assert(AhaMarkLink(name).toHtmlString().contains(s"""href="/w/${logics.wikis.PageNameUrl.encode(name)}""""), name)
      }
    }

    "is escaped after the name too, and when it is a place on its own page" in {
      assert(AhaMarkLink("끄적끄적201008#한글 절", "절").toHtmlString().contains("""href="/w/%EB%81%84%EC%A0%81%EB%81%84%EC%A0%81201008#%ED%95%9C%EA%B8%80%20%EC%A0%88""""))
      assert(AhaMarkLink("#한글").toHtmlString().contains("""href="#%ED%95%9C%EA%B8%80""""))
      assert(AhaMarkLink("?q=한글").toHtmlString().contains("""href="?q=%ED%95%9C%EA%B8%80""""))
    }
  }

  // Written escaped or not, an address outside the wiki is one link: the address asked for has its
  // letters escaped, and the words shown are the letters. Until 2026-12-20 both were as written.
  "an address outside the wiki" - {
    val escaped = "https://ko.wikipedia.org/wiki/%ED%99%94%EC%9D%B4%ED%8A%B8_%EC%B9%BC%EB%9D%BC_(%EB%93%9C%EB%9D%BC%EB%A7%88)"
    val letters = "https://ko.wikipedia.org/wiki/화이트_칼라_(드라마)"

    "is asked for escaped, however it was written" in {
      assert(AhaMarkLink(escaped).toHtmlString().contains(s"""href="$escaped""""))
      assert(AhaMarkLink(letters).toHtmlString().contains(s"""href="$escaped""""))
    }

    "is shown in letters, however it was written" in {
      assert(AhaMarkLink(escaped).toHtmlString().contains(s""">$letters</a>"""))
      assert(AhaMarkLink(letters).toHtmlString().contains(s""">$letters</a>"""))
    }

    "keeps an escape that is no letter, and a name given to it" in {
      assert(AhaMarkLink("https://en.wikipedia.org/wiki/What_If...%3F_(TV_series)").toHtmlString().contains(""">https://en.wikipedia.org/wiki/What_If...%3F_(TV_series)</a>"""))
      assert(AhaMarkLink(escaped, "Wikipedia").toHtmlString().contains(""">Wikipedia</a>"""))
    }
  }

  "a link to the page it is on" - {
    def on(page: String): ContextWikiPage = new ContextWikiPage(Seq(page), RenderingMode.Normal)

    "is bold, not a link" in {
      assert(AhaMarkLink("Elsewhere").toHtmlString(Set("Elsewhere")) === "<b>Elsewhere</b>")
    }

    "writes the page's name as text" in {
      assert(AhaMarkLink("Jerry & Marge Go Large")(on("Jerry & Marge Go Large")).toHtmlString() === "<b>Jerry &amp; Marge Go Large</b>")
      assert(AhaMarkLink("<i>Markup</i>")(on("<i>Markup</i>")).toHtmlString() === "<b>&lt;i&gt;Markup&lt;/i&gt;</b>")
    }

    "writes its alias as text" in {
      assert(AhaMarkLink("Elsewhere", "<i>here</i> & now").toHtmlString() === "<b>&lt;i&gt;here&lt;/i&gt; &amp; now</b>")
    }

    "is XML, which #!Schema reads it as" in {
      val html = AhaMarkLink("Jerry & Marge Go Large")(on("Jerry & Marge Go Large")).toHtmlString()

      assert(scala.xml.XML.loadString(html).text === "Jerry & Marge Go Large")
    }
  }

  // What the link is drawn as and whether it is stored as one are decided by the same check, which
  // reads the link without its `wiki:`. Until 2026-12-19 the storing side read it as written.
  "a place on the page it is on, with no page name" - {
    "is drawn as that place, written with wiki: or not" in {
      for (uri <- Seq("#section", "wiki:#section", "?q=10", "wiki:?q=10")) {
        val html = AhaMarkLink(uri).toHtmlString(Set("Page"))

        assert(html.contains(s"""href="${uri.stripPrefix("wiki:")}""""), uri)
        assert(!html.contains("missing"), uri)
      }
    }
  }

  "a query after a name is left as it was" in {
    val html = AhaMarkLink("Page?revision=3").toHtmlString(Set("Page"))

    assert(html.contains("""href="/w/Page?revision=3""""))
    assert(!html.contains("missing"))
  }

  // What is stored is what backlinks, the adjacent-pages graph and the page map look a page up by,
  // so it is the page's name, split off as the address's is. Until 2026-12-19 the anchor or query
  // was stored with it, and `[끄적끄적201008#D2010-08-14 2010-08-14]` was not among the backlinks of
  // 끄적끄적201008.
  "the link it is stored as" - {
    "goes to the page, not to a place in it" in {
      assert(AhaMarkLink("끄적끄적201008#D2010-08-14", "2010-08-14").toLink("26년").dst === "끄적끄적201008")
      assert(AhaMarkLink("wiki:Page#section").toLink("Src").dst === "Page")
    }

    "leaves out a query" in {
      assert(AhaMarkLink("Page?revision=3").toLink("Src").dst === "Page")
    }

    "keeps a ? that does not start a query" in {
      assert(AhaMarkLink("What If...?: Season One").toLink("Src").dst === "What If...?: Season One")
    }

    "keeps where it is from and its alias" in {
      val link = AhaMarkLink("Page#section", "here").toLink("Src")

      assert((link.src, link.alias) === ("Src", "here"))
    }

    "leaves an address outside the wiki whole" in {
      assert(AhaMarkLink("https://example.com/a?b=1#c").toLink("Src").dst === "https://example.com/a?b=1#c")
    }
  }
}
