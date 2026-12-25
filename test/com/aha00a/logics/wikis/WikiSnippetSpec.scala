package com.aha00a.logics.wikis

import logics.ScreenLanguage.Language
import logics.wikis.{PageNameUrl, WikiSnippet}
import org.scalatest.freespec.AnyFreeSpec

/**
 * The page a reader sees for a name that does not exist, and the templates it offers.
 *
 * A blank line in a bullet list ends the list, so the one thing worth pinning is that offering no
 * templates leaves the list exactly as it was, and offering some adds items inside it.
 */
class WikiSnippetSpec extends AnyFreeSpec {
  "without templates" - {
    val text = WikiSnippet.notFound("Missing", Seq.empty, Language.English)

    "the list is one block: no blank line between its items" in {
      val items = text.linesIterator.dropWhile(!_.startsWith("== Possible actions")).drop(1).toSeq
      assert(items.nonEmpty && items.forall(_.startsWith(" * ")), items.mkString("\n"))
    }

    "still offers to create the page" in {
      assert(text.contains("""create page</a>"""))
      assert(!text.contains("create from template"))
    }
  }

  "with templates" - {
    val text = WikiSnippet.notFound("Missing", Seq("Template:Person", "Template:Restaurant Review"), Language.English)
    val items = text.linesIterator.dropWhile(!_.startsWith("== Possible actions")).drop(1).toSeq

    "each is an item in the same list" in {
      assert(items.forall(_.startsWith(" * ")), items.mkString("\n"))
      assert(items.count(_.contains("create from template")) === 2)
    }

    "links to the editor on this page with the template named, encoded" in {
      assert(text.contains("""href="?action=edit&amp;template=Template%3APerson""""))
    }

    "shows the template's name without the prefix" in {
      assert(text.contains("create from template: Person</a>"))
      assert(text.contains("create from template: Restaurant Review</a>"))
    }

    "keeps a ) or markup in a template's name from ending the macro or opening a tag" in {
      val hostile = WikiSnippet.notFound("Missing", Seq("Template:A) <b>x</b>"), Language.English)
      val line = hostile.linesIterator.find(_.contains("create from template")).get
      assert(line.endsWith(")]]"), line)
      assert(!line.contains("<b>"), line)
      assert(line.count(_ == ')') === 1, line)
    }
  }

  // In the reader's language (FrameText). The texts go into markup as they are, so in either
  // language the page must keep its one heading, its one Html macro per action and its links.
  "for a Korean reader" - {
    val text = WikiSnippet.notFound("없는문서", Seq("Template:Person"), Language.Korean)

    "says so in Korean" in {
      assert(text.contains("이 문서는 아직 없습니다."))
      assert(text.contains("== 할 수 있는 것"))
      assert(text.contains("""rel="nofollow">이 문서 만들기</a>)]]"""))
      assert(text.contains("틀로 만들기: Person</a>)]]"))
    }

    "keeps the search links whole" in {
      assert(text.contains("""["https://google.com/search?q=없는문서" 없는문서] — Google 에서 찾기"""))
      assert(!text.contains("Search ["))
    }
  }

  // Since 2026-12-21: the pages whose names are close (SimilarPageNames), and a link to this wiki's
  // search, first among the searches.
  "close names and this wiki's search" - {
    "the close names are links under a heading of their own, before the actions" in {
      val text = WikiSnippet.notFound("AiAgnet", Seq.empty, Language.English, Seq("AiAgent", "Agent"))
      val lines = text.linesIterator.toSeq
      val heading = lines.indexOf("== Did you mean")
      assert(heading > 0 && heading < lines.indexWhere(_.startsWith("== Possible actions")), text)
      assert(lines(heading + 1) === """ * [[Html(<a href="/w/AiAgent" rel="nofollow">AiAgent</a>)]]""")
      assert(lines(heading + 2) === """ * [[Html(<a href="/w/Agent" rel="nofollow">Agent</a>)]]""")
    }

    "without close names there is no such heading, and the actions follow the body as before" in {
      val text = WikiSnippet.notFound("Missing", Seq.empty, Language.English)
      assert(!text.contains("Did you mean"))
      assert(text.contains("This page does not exist.\n== Possible actions"))
    }

    "a close name that holds markup or a parenthesis is text, in one Html macro" in {
      val text = WikiSnippet.notFound("Missing", Seq.empty, Language.English, Seq("A) <b>x</b>"))
      val line = text.linesIterator.find(_.contains("/w/A")).get
      assert(line.endsWith(")]]"), line)
      assert(!line.contains("<b>"), line)
      assert(line.count(_ == ')') === 1, line)
    }

    "a close name with a parenthesis has the page's own address, as a browser reads it" in {
      val text = WikiSnippet.notFound("XXX", Seq.empty, Language.English, Seq("XXX (MovieSeries)"))
      val line = text.linesIterator.find(_.contains("/w/XXX")).get
      val href = """href="([^"]*)"""".r.findFirstMatchIn(line).get.group(1)
      assert(href.replace("&#41;", ")") === "/w/" + PageNameUrl.encode("XXX (MovieSeries)"))
      assert(line.count(_ == ')') === 1, line)
    }

    "searches this wiki for the name, in the actions list, before Google" in {
      val text = WikiSnippet.notFound("없는 문서", Seq.empty, Language.Korean)
      val items = text.linesIterator.dropWhile(!_.startsWith("== 할 수 있는 것")).drop(1).toSeq
      val wiki = items.indexWhere(_.contains("이 위키에서 찾기"))
      assert(wiki > 0 && wiki < items.indexWhere(_.contains("Google")), items.mkString("\n"))
      assert(items(wiki).contains("""href="/search?q=%EC%97%86%EB%8A%94%20%EB%AC%B8%EC%84%9C""""), items(wiki))
    }
  }
}
