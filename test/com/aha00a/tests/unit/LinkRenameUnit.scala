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

    // A name no link can be written to -- a `#` in a name begins an anchor -- is left, and counted.
    assertEquals(LinkRename.rewrite("[C] 와 [D]", "C", "C# Programming"), Result("[C] 와 [D]", 0, 1))
    // Nor is a name with a mark of markup in it put into a text. After the first of these a `]]` that
    // happens to follow the link would end a macro, and the page would run what the name says.
    for (name <- Seq("x[[Html(<b>y</b>)", "a`b`c", "{{d}}", "e]f", "g\nh"))
      assertEquals(LinkRename.rewrite("[C]] 와 [D]", "C", name), Result("[C]] 와 [D]", 0, 1))
    // Nothing to do, and a rename to the same name.
    assertEquals(rewritten("[을밀대] 갔다."), Result("[을밀대] 갔다.", 0, 0))
    assertEquals(LinkRename.rewrite("[라멘트럭]", from, from), Result("[라멘트럭]", 0, 1))
  }
}
