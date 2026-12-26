package com.aha00a.tests.unit

import com.aha00a.tests.TestUtil
import logics.wikis.ExtractConvertInjectInterpreter
import logics.wikis.interpreters.InterpreterWiki
import models.ContextWikiPage

object InterpreterWikiUnit {
  def run(testUtil: TestUtil)(implicit contextWikiPage: ContextWikiPage): Unit = {
    import testUtil.assertEquals

    val html = InterpreterWiki.toHtmlString("= Title = #custom-id .hero .compact")
    assert(html.contains("""<div class="HeadingWrappercustom-id">"""))
    assert(html.contains("""<h1 id="custom-id" class="Headinghero Headingcompact">"""))

    val generatedHeadingHtml = InterpreterWiki.toHtmlString("== See Also == #See-Also-Generated.generated")
    assert(generatedHeadingHtml.contains("""<h2 id="See-Also-Generated" class="Headinggenerated generated">"""))
    assert(!generatedHeadingHtml.contains("""data-edit-link="""))

    // A heading's anchor and table-of-contents entry are the words its links show, read by the link
    // grammar itself rather than by a copy of it that knew only the space form.
    assertEquals(
      InterpreterWiki.linksAsText("""[KR|대한민국] [CSharp C#] [wiki:FrontPage] [wiki:FrontPage 대문] ["Dev Api"] ["Dev Api" API] [https://aha00a.com 홈] [#a 절] \[KR|x] http://aha00a.com"""),
      """대한민국 CSharp C# FrontPage 대문 Dev Api API 홈 절 \[KR|x] http://aha00a.com""")
    // A heading's anchor is its words, a code span's text included and a macro's HTML left out.
    // Until 2026-11-21 it was built while code spans and macros were still placeholders, which
    // were then filled in inside the attributes: `=== `JsonResults`` got the anchor
    // `#<code>JsonResults</code>`, and a quote in the span or any macro ended the id attribute.
    locally {
      val code = InterpreterWiki.toHtmlString("=== `JsonResults` ===")
      assert(code.contains("""<h3 id="JsonResults" class="">"""), code)
      assert(code.contains("""<div class="HeadingWrapperJsonResults""""), code)
      assert(code.contains("<code>JsonResults</code></h3>"), code)
      val quoted = InterpreterWiki.toHtmlString("""== `git commit -m "x"` ==""")
      assert(quoted.contains("""<h2 id="git-commit--m-&quot;x&quot;" class="">"""), quoted)
      assert(quoted.contains("""<code>git commit -m &quot;x&quot;</code></h2>"""), quoted)
      val withMacro = InterpreterWiki.toHtmlString("== [[Kbd(Ctrl S)]] 저장 ==")
      assert(withMacro.contains("""<h2 id="저장" class="">"""), withMacro)
      assert(withMacro.contains("""<kbd>Ctrl</kbd>"""), withMacro)
    }
    // A section written `==>` says so in its class, and so does each one under it, up to a heading as
    // high: the stylesheet draws them folded until AhaWiki.Fold.js is there. `=>` folds nothing.
    locally {
      val folds = """class="HeadingWrapper([^" ]+) ?([^"]*)"""".r.findAllMatchIn(InterpreterWiki.toHtmlString(
        "=> Title\n== Open\n=== Child\n==> Folded\n=== Under\n===> Own\n==== Deep\n=== After own\n== Next\n=== Last\n===> A\n===> B\n==== Under B\n=== C"
      )).map(m => m.group(1) -> m.group(2)).toSeq
      assertEquals(folds, Seq(
        "Title" -> "", "Open" -> "", "Child" -> "",
        "Folded" -> "sectionCollapsed", "Under" -> "sectionUnderCollapsed", "Own" -> "sectionCollapsed sectionUnderCollapsed",
        "Deep" -> "sectionUnderCollapsed", "After-own" -> "sectionUnderCollapsed",
        "Next" -> "", "Last" -> "", "A" -> "sectionCollapsed", "B" -> "sectionCollapsed", "Under-B" -> "sectionUnderCollapsed", "C" -> ""))
    }
    // A link to the page it is on is bold text. Its label reaches it with `<` already escaped by
    // the line's renderer, so no tag in it is drawn (checked 2026-11-21, when it was suspected).
    locally {
      val self = InterpreterWiki.toHtmlString(s"[${contextWikiPage.name}|<i>x</i>]")
      assert(!self.contains("<i>x</i>"), self)
    }
    val pipedHeadingHtml = InterpreterWiki.toHtmlString("== [KR|대한민국] ==")
    assert(pipedHeadingHtml.contains("""<div class="HeadingWrapper대한민국">"""))
    assert(pipedHeadingHtml.contains("""<h2 id="대한민국" class="">"""))

    val htmlColumns = InterpreterWiki.toHtmlString("""<Columns count=\"3\" gap=\"16\" minWidth=\"220\">\n 1. a\n 1. b\n 1. c\n</Columns>""")

    val htmlDiv = InterpreterWiki.toHtmlString("""<div id=\"box\" class=\"card\" style=\"color:red\" onclick=\"evil()\">\n 1. [FrontPage]\n</div>""")

    {
      val extractor = new ExtractConvertInjectInterpreter() {
        override def getUniqueKey: String = "EXTRACTED_EXTRACTED_EXTRACTED_EXTRACTED"
      }
      val normal = """ 1. aaa [[[111]]] bbb
                     | 1. ccc""".stripMargin
      val extractedNormal = extractor.extract(normal)

      assertEquals(extractedNormal, """ 1. aaa EXTRACTED_EXTRACTED_EXTRACTED_EXTRACTED bbb
                                     | 1. ccc""".stripMargin)
      assertEquals(extractor.originalLineNumber(1), 1)
      assertEquals(extractor.originalLineNumber(2), 2)
    }

    {
      val extractor = new ExtractConvertInjectInterpreter() {
        override def getUniqueKey: String = "EXTRACTED_EXTRACTED_EXTRACTED_EXTRACTED"
      }
      val abnormal = """ 1. aaa [[[
                       |111
                       |222
                       |333
                       |]]] bbb
                       | 1. ccc""".stripMargin
      val extractedAbnormal = extractor.extract(abnormal)

      assertEquals(extractedAbnormal, """ 1. aaa EXTRACTED_EXTRACTED_EXTRACTED_EXTRACTED bbb
                                       | 1. ccc""".stripMargin)
      assertEquals(extractor.originalLineNumber(1), 1)
      assertEquals(extractor.originalLineNumber(2), 6)
    }
  }
}
