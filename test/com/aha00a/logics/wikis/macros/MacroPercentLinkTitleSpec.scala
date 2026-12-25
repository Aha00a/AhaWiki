package logics.wikis.macros

import models.tables.Site
import org.scalatest.freespec.AnyFreeSpec

class MacroPercentLinkTitleSpec extends AnyFreeSpec {
  "toHtmlString" - {
    "opens sister wiki links in a new window" in {
      val html = MacroPercentLinkTitle.toHtmlString(
        "0.42, AHA:Some Page, \"\"",
        pageNames = Set.empty,
        sites = Seq(Site(2, "Aha", "AHA", "aha.example")),
      )

      assert(html.contains("""href="https://aha.example/w/Some%20Page""""))
      assert(html.contains("""target="_blank" rel="noopener""""))
      assert(html.contains("AHA:Some Page</a>"))
    }

    "keeps current-site pages in the same window" in {
      val html = MacroPercentLinkTitle.toHtmlString(
        "0.42, AHA:Some Page, \"\"",
        pageNames = Set("AHA:Some Page"),
        sites = Seq(Site(2, "Aha", "AHA", "aha.example")),
      )

      assert(!html.contains("""target="_blank""""))
    }

    // MacroSimilarPages writes the page name in unquoted; this name broke a list on aha00a.com.
    "takes a page name with commas whole" in {
      val html = MacroPercentLinkTitle.toHtmlString(
        "0.34, 사랑따윈 필요없어, 여름, \"\"",
        pageNames = Set("사랑따윈 필요없어, 여름"),
        sites = Seq.empty,
      )

      assert(html.contains("사랑따윈 필요없어, 여름</a>"))
      assert(html.contains("34.00%"))
    }

    // The route for a page takes its name escaped. Until 2026-12-25 this macro gave it the name as
    // written, and every similar-pages list linked to `/w/Dev Page`.
    "writes the address of a page of this wiki escaped, whatever its name holds" in {
      def href(name: String): String = MacroPercentLinkTitle.resolveLink(name, Set(name), Seq.empty).href

      assert(href("Dev Page") === "/w/Dev%20Page")
      assert(href("승리호") === "/w/%EC%8A%B9%EB%A6%AC%ED%98%B8")
      // A ? began a query, and the link went to the page named by what came before it.
      assert(href("What If...?") === "/w/What%20If...%3F")
      // The spelling is the one a page's address has, PageNameUrl's: the colon as written.
      assert(href("후궁: 제왕의 첩") === "/w/%ED%9B%84%EA%B6%81:%20%EC%A0%9C%EC%99%95%EC%9D%98%20%EC%B2%A9")
    }

    "writes it so for a name that reads like another wiki's when there is no such wiki" in {
      assert(MacroPercentLinkTitle.resolveLink("Nowhere:어떤 문서", Set.empty, Seq.empty).href === "/w/Nowhere:%EC%96%B4%EB%96%A4%20%EB%AC%B8%EC%84%9C")
    }

    "keeps a title with commas apart from the link" in {
      val html = MacroPercentLinkTitle.toHtmlString(
        "0.5, A, B, \"x, y\"",
        pageNames = Set("A, B"),
        sites = Seq.empty,
      )

      assert(html.contains("A, B</a>"))
      assert(html.contains("<span>x, y</span>"))
    }
  }
}
