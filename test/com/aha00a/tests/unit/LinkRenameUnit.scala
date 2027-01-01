package com.aha00a.tests.unit

import com.aha00a.tests.TestUtil
import logics.wikis.LinkRename
import logics.wikis.LinkRename.Result
import models.ContextWikiPage

/**
 * What a rename makes of a text that links to the page it moves (LinkRename, since 2026-12-30): every
 * way a link is written, and what is no link and stays as it is written.
 */
object LinkRenameUnit {
  /**
   * The heading a page begins with, written for the name its page is moved to (PageLogic.withTitle):
   * the name alone, or with a link to the page above where the two share their words, as most
   * headings of a wiki with a hierarchy are written.
   */
  private def testHeadings()(implicit contextWikiPage: ContextWikiPage): Unit = {
    def moved(text: String, name: String, newName: String): String = logics.wikis.PageLogic.withTitle(text, name, newName)
    def same(actual: String, expected: String): Unit = if (actual != expected) throw new AssertionError(s"\n  actual: $actual\nexpected: $expected")

    // The name alone, under the `#!` lines, with its line's end kept.
    same(moved("= 을밀대\n냉면\n", "을밀대", "을밀대(마포본점)"), "= 을밀대(마포본점)\n냉면\n")
    same(moved("#!read all\n= Old\r\nwords about Old\n== Old\n", "Old", "New Name"), "#!read all\n= New Name\r\nwords about Old\n== Old\n")

    // A link to the page above stays where the new name still has its words standing as they stood.
    same(moved("= [Dev] Api\n", "Dev Api", "Dev Api Keys"), "= [Dev] Api Keys\n")
    same(moved("= [본죽](합정역점)\n", "본죽(합정역점)", "본죽(합정점)"), "= [본죽](합정점)\n")
    same(moved("= [Macro]PageList\n", "MacroPageList", "MacroPageIndex"), "= [Macro]PageIndex\n")
    same(moved("= [\"Dev\"] Api\n", "Dev Api", "Dev Web Api"), "= [\"Dev\"] Web Api\n")
    same(moved("= [Development|Dev] Api\n", "Dev Api", "Dev Rest"), "= [Development|Dev] Rest\n")
    // Two of them, and one that is not at the heading's start.
    same(moved("= [AWS] [EC2] Keys\n", "AWS EC2 Keys", "AWS EC2 Key Pairs"), "= [AWS] [EC2] Key Pairs\n")
    same(moved("= Using [Redis]\n", "Using Redis", "Caching with Redis"), "= Caching with [Redis]\n")

    // Where the new name has not got them so, the page has left what the link named: the name alone.
    same(moved("= [Dev] Api\n", "Dev Api", "Developer Api"), "= Developer Api\n")
    same(moved("= [Dev] Api\n", "Dev Api", "Api Reference"), "= Api Reference\n")
    same(moved("= [본죽](합정역점)\n", "본죽(합정역점)", "죽이야기(합정점)"), "= 죽이야기(합정점)\n")
    same(moved("= [본죽](합정역점)\n", "본죽(합정역점)", "본죽집(합정점)"), "= 본죽집(합정점)\n")
    same(moved("= [AWS] [EC2] Keys\n", "AWS EC2 Keys", "EC2 on AWS"), "= EC2 on AWS\n")
    // A link to the page itself, which names the old name: the new one alone.
    same(moved("= [Old]\n", "Old", "New"), "= New\n")

    // The author's own words stay: a heading that reads as something else, one that is not the first
    // line, one of another level, and one that is folded or has an id.
    for ((text, name) <- Seq(
      "= Access Control 접근 제어\n" -> "AccessControl",
      "= [Dev] WebSocket 구현 정리\n" -> "Dev WebSocket",
      "words\n= Old\n" -> "Old",
      "== Old\n" -> "Old",
      "==> Old\n" -> "Old",
      "= Old = #old\n" -> "Old",
      "= `Old`\n" -> "Old",
    )) same(moved(text, name, "New"), text)
    // And every one, when the new name would not be read in a heading as itself.
    for (newName <- Seq("New [[Br]] Name", "New `x`", "New =", "New\nName"))
      same(moved("= [Dev] Api\n", "Dev Api", newName), "= [Dev] Api\n")
  }

  def run(testUtil: TestUtil)(implicit contextWikiPage: ContextWikiPage): Unit = {
    import testUtil.assertEquals

    val (from, to) = ("라멘트럭", "라멘트럭(상수본점)")
    def rewritten(text: String): Result = LinkRename.rewrite(text, from, to)

    // Each form a link has, kept as it was written.
    assertEquals(rewritten("[라멘트럭] 에 갔다."), Result("[라멘트럭(상수본점)] 에 갔다.", 1, 0))
    assertEquals(rewritten("[라멘트럭|그 집]"), Result("[라멘트럭(상수본점)|그 집]", 1, 0))
    assertEquals(rewritten("""["라멘트럭"]"""), Result("""["라멘트럭(상수본점)"]""", 1, 0))
    assertEquals(rewritten("""["라멘트럭" 그 집]"""), Result("""["라멘트럭(상수본점)" 그 집]""", 1, 0))
    assertEquals(rewritten("[wiki:라멘트럭]"), Result("[wiki:라멘트럭(상수본점)]", 1, 0))
    // What follows the name stays after the new one.
    assertEquals(rewritten("[라멘트럭#메뉴 메뉴]"), Result("[라멘트럭(상수본점)#메뉴 메뉴]", 1, 0))
    assertEquals(rewritten("[라멘트럭#메뉴]"), Result("[라멘트럭(상수본점)#메뉴]", 1, 0))
    // Two on a line, and one among other links.
    assertEquals(rewritten("[라멘트럭] 과 [라멘트럭|거기], [을밀대] 도."), Result("[라멘트럭(상수본점)] 과 [라멘트럭(상수본점)|거기], [을밀대] 도.", 2, 0))
    // A line's end is kept, `\r` and all, and so is every other line.
    assertEquals(rewritten("= 2019-12-28\r\n * [라멘트럭] 갔다.\r\n * 끝\r\n"), Result("= 2019-12-28\r\n * [라멘트럭(상수본점)] 갔다.\r\n * 끝\r\n", 1, 0))

    // A name with a space in it, and one that only some forms can hold.
    assertEquals(LinkRename.rewrite("[Forrest Gump] 봤다.", "Forrest Gump", "Forrest Gump (Movie)"), Result("[Forrest Gump (Movie)] 봤다.", 1, 0))
    assertEquals(LinkRename.rewrite("[Gump]", "Gump", "Forrest Gump"), Result("[Forrest Gump]", 1, 0))
    // `[Forrest Gump#cast cast]` would be the page «Forrest» with words: the bar holds it.
    assertEquals(LinkRename.rewrite("[Gump#cast cast]", "Gump", "Forrest Gump"), Result("[Forrest Gump#cast|cast]", 1, 0))
    // `[AWS: Lambda]` alone would be read as an address with words after it.
    assertEquals(LinkRename.rewrite("[Lambda]", "Lambda", "AWS: Lambda"), Result("""["AWS: Lambda"]""", 1, 0))

    // In a block whose lines are wiki text.
    assertEquals(rewritten("[[[#!Table tsv 1\nName\tNote\n[라멘트럭]\t맛있다\n]]]\n"), Result("[[[#!Table tsv 1\nName\tNote\n[라멘트럭(상수본점)]\t맛있다\n]]]\n", 1, 0))
    assertEquals(rewritten("[[[#!Quote\n[라멘트럭] 은 줄이 길다\n]]]\n"), Result("[[[#!Quote\n[라멘트럭(상수본점)] 은 줄이 길다\n]]]\n", 1, 0))

    // A page that sends its reader on to the old name sends them to the new.
    assertEquals(rewritten("#!redirect 라멘트럭"), Result("#!redirect 라멘트럭(상수본점)", 1, 0))
    assertEquals(rewritten("#!redirect 라멘트럭#메뉴\n"), Result("#!redirect 라멘트럭(상수본점)#메뉴\n", 1, 0))
    assertEquals(rewritten("#!redirect 을밀대"), Result("#!redirect 을밀대", 0, 0))

    // What is no link is not touched: a code span, a block that shows its text, an escaped bracket,
    // another page whose name begins the same, and the name written without brackets.
    for (text <- Seq(
      "`[라멘트럭]` 이라고 쓴다.",
      "``[라멘트럭]``",
      "[[[#!Vim\n[라멘트럭]\n]]]\n",
      "[[[\n[라멘트럭]\n]]]\n",
      """\[라멘트럭]""",
      "[라멘트럭집] 과 [라멘트럭 2호점]",
      "라멘트럭 에 갔다.",
    )) assertEquals(rewritten(text), Result(text, 0, 0))
    // Beside one that is.
    assertEquals(rewritten("`[라멘트럭]` 이라고 쓰면 [라멘트럭] 이 된다."), Result("`[라멘트럭]` 이라고 쓰면 [라멘트럭(상수본점)] 이 된다.", 1, 0))
    assertEquals(rewritten("[[[#!Vim\n[라멘트럭]\n]]]\n[라멘트럭]\n"), Result("[[[#!Vim\n[라멘트럭]\n]]]\n[라멘트럭(상수본점)]\n", 1, 0))

    // A value of a #!Schema block that is the old name is drawn as a link to the page, and goes with it:
    // the whole cell, in any place after the property, and no cell that only begins with the name.
    val branch = "= 라멘트럭(홍대점)\n[[[#!Schema Restaurant\nname\t라멘트럭(홍대점)\nparentOrganization\t라멘트럭\nkeywords\t라멘트럭 2호점\t라멘트럭\n# parentOrganization\t라멘트럭\n]]]\n[라멘트럭] 의 지점.\n"
    assertEquals(rewritten(branch), Result(
      "= 라멘트럭(홍대점)\n[[[#!Schema Restaurant\nname\t라멘트럭(홍대점)\nparentOrganization\t라멘트럭(상수본점)\nkeywords\t라멘트럭 2호점\t라멘트럭(상수본점)\n# parentOrganization\t라멘트럭\n]]]\n[라멘트럭(상수본점)] 의 지점.\n",
      1, 0, values = 2, valuesLeft = 0))
    // The page that moves keeps its own: they say what the thing is called.
    assertEquals(LinkRename.rewrite(branch, from, to, values = false), Result(branch.replace("[라멘트럭]", "[라멘트럭(상수본점)]"), 1, 0))
    // With no link beside it, with a line's `\r`, and in a block that only shows how one is written.
    assertEquals(rewritten("[[[#!Schema Movie\r\ndirector\t라멘트럭\r\n]]]\r\n"), Result("[[[#!Schema Movie\r\ndirector\t라멘트럭(상수본점)\r\n]]]\r\n", 0, 0, values = 1))
    assertEquals(rewritten("[[[#!Vim\n[[[#!Schema Movie\ndirector\t라멘트럭\n]]]\n"), Result("[[[#!Vim\n[[[#!Schema Movie\ndirector\t라멘트럭\n]]]\n", 0, 0))
    // A name with a mark of markup in it is put into no value either, and the value is counted as left.
    assertEquals(LinkRename.rewrite("[[[#!Schema Movie\ndirector\tC\n]]]\n", "C", "x[[Html(<b>y</b>)"), Result("[[[#!Schema Movie\ndirector\tC\n]]]\n", 0, 0, values = 0, valuesLeft = 1))

    // A row of a #!Map that is named as the page is drawn as the page, and goes with it: the whole cell
    // under Name, in a table read as tabs, with a line's `\r` kept.
    def rows(text: String): (String, Int) = { val result = rewritten(text); (result.text, result.rows) }
    val places = "[[[#!Map home=집 pages=Restaurant\nName\tScore\tAddress\n라멘트럭\t\t\n라멘트럭 2호점\t7\t서울\n다른 곳\t\t라멘트럭\n]]]\n"
    assertEquals(rows(places), (places.replace("\n라멘트럭\t\t\n", "\n라멘트럭(상수본점)\t\t\n"), 1))
    assertEquals(rows("[[[#!Map\r\nAddress\tName\r\n서울\t라멘트럭\r\n]]]\r\n"), ("[[[#!Map\r\nAddress\tName\r\n서울\t라멘트럭(상수본점)\r\n]]]\r\n", 1))
    // The map's `home=` names the row it opens round, without the name's spaces, and goes with the row.
    assertEquals(LinkRename.rewrite("[[[#!Map home=옛집 pages=Restaurant\nName\tScore\n옛 집\t\n]]]\n", "옛 집", "새 집 (2호)").text, "[[[#!Map home=새집(2호) pages=Restaurant\nName\tScore\n새 집 (2호)\t\n]]]\n")
    assertEquals(rows("[[[#!Map HOME=라멘트럭\r\nName\r\n라멘트럭\r\n]]]\r\n"), ("[[[#!Map HOME=라멘트럭(상수본점)\r\nName\r\n라멘트럭(상수본점)\r\n]]]\r\n", 1))
    // Not the home of another place, nor of a map that has no row of the name.
    assertEquals(rows("[[[#!Map home=다른곳 pages=Restaurant\nName\n라멘트럭\n다른 곳\n]]]\n"), ("[[[#!Map home=다른곳 pages=Restaurant\nName\n라멘트럭(상수본점)\n다른 곳\n]]]\n", 1))
    assertEquals(rows("[[[#!Map home=라멘트럭\nName\n다른 곳\n]]]\n"), ("[[[#!Map home=라멘트럭\nName\n다른 곳\n]]]\n", 0))
    // With a link beside the map, both.
    assertEquals(rewritten("[라멘트럭]\n[[[#!Map\nName\n라멘트럭\n]]]\n").copy(left = 0), Result("[라멘트럭(상수본점)]\n[[[#!Map\nName\n라멘트럭(상수본점)\n]]]\n", 1, 0, rows = 1))
    // Not in a map that is a copy of a sheet, which would write the old name back; not under another
    // column; not the line that names the columns; and not in a block that only shows how one is written.
    for (text <- Seq(
      "[[[#!Map https://docs.google.com/spreadsheets/d/x/edit#gid=0 All\nName\tScore\n라멘트럭\t7\n]]]\n",
      "[[[#!Map\nPlace\tAddress\n라멘트럭\t서울\n]]]\n",
      "[[[#!Map\n라멘트럭\tName\n서울\t다른 곳\n]]]\n",
      "[[[#!Vim\n[[[#!Map\nName\n라멘트럭\n]]]\n",
    )) assertEquals(rows(text), (text, 0))
    // A name with a mark of markup in it is put into no row either.
    assertEquals(LinkRename.rewrite("[[[#!Map\nName\nC\n]]]\n", "C", "x[[Html(<b>y</b>)").rows, 0)

    // A name no link can be written to -- a `#` in a name begins an anchor -- is left, and counted.
    assertEquals(LinkRename.rewrite("[C] 와 [D]", "C", "C# Programming"), Result("[C] 와 [D]", 0, 1))
    // Nor is a name with a mark of markup in it put into a text. After the first of these a `]]` that
    // happens to follow the link would end a macro, and the page would run what the name says.
    for (name <- Seq("x[[Html(<b>y</b>)", "a`b`c", "{{d}}", "e]f", "g\nh"))
      assertEquals(LinkRename.rewrite("[C]] 와 [D]", "C", name), Result("[C]] 와 [D]", 0, 1))
    testHeadings()
    // Nothing to do, and a rename to the same name.
    assertEquals(rewritten("[을밀대] 갔다."), Result("[을밀대] 갔다.", 0, 0))
    assertEquals(LinkRename.rewrite("[라멘트럭]", from, from), Result("[라멘트럭]", 0, 1))
  }
}
