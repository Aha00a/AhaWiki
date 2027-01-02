package com.aha00a.tests.unit

import com.aha00a.tests.TestUtil
import logics.wikis.interpreters.{InterpreterSchema, InterpreterWiki, Interpreters}
import logics.wikis.interpreters.ahaMark.AhaMarkLink
import models.ContextWikiPage
import play.api.mvc.{AnyContent, Request}

import java.nio.file.{Files, Paths}

object InterpreterBlockUnit {
  def run(testUtil: TestUtil)(implicit request: Request[AnyContent], contextWikiPage: ContextWikiPage): Unit = {
    import testUtil.assertEquals

    assertEquals(Interpreters.getInterpreter("#!Vim scala\nprintln(1)").map(_.name), Some("Vim"))
    assertEquals(Interpreters.getInterpreter("#!read all\n#!write aha00a\n#!Vim scala\nprintln(1)").map(_.name), Some("Vim"))
    assertEquals(Interpreters.getInterpreter("plain text").map(_.name), Some("Wiki"))

    // A block that throws while rendering shows an error box where it stands; the page around it
    // lives. Until 2026-09-26 the exception went up and the whole page answered 500.
    def testFailingBlockStaysInItsBox(): Unit = {
      val failing = new logics.wikis.interpreters.TraitInterpreter {
        override val name: String = "Failing"
        override def toHtmlString(content: String)(implicit wikiContext: ContextWikiPage): String =
          throw new IllegalStateException("<boom>")
        override def toSeqLink(content: String)(implicit wikiContext: ContextWikiPage): Seq[models.tables.CalculatedLink] = Seq()
      }
      val html = Interpreters.render(failing, "#!Failing\nbody")
      assertEquals(html.startsWith("<div class=\"error\">#!Failing failed - "), true)
      assertEquals(html.contains("IllegalStateException"), true)
      // What the exception says is text, not markup.
      assertEquals(html.contains("<boom>"), false)
      assertEquals(html.contains("&lt;boom&gt;"), true)
      // A block that renders is untouched by the net.
      assertEquals(Interpreters.render(InterpreterWiki, "plain") == InterpreterWiki.toHtmlString("plain"), true)
    }; testFailingBlockStaysInItsBox()

    // wiki.less draws a class's icon by the name a link to the class carries, `schema-video-game`, which
    // AhaMarkLink makes of the class's own. A rule that spells one wrong draws nothing and says nothing:
    // `schema-cognag` was right while the wiki said Cognag, the wiki was corrected, and until 2026-12-26
    // Cognac's links had the puzzle piece of a class without an icon. So the names in the rules are
    // looked for among those the engine writes: every class's, and the index's, `schema:Schema`.
    def testSchemaIconsAreForClassesThereAre(): Unit = {
      val written = ("Schema" +: logics.CalculatedSchemaOrg.mapClass.keys.toSeq).flatMap { name =>
        """ class="schema schema-link (schema-[a-z0-9-]+)""".r
          .findFirstMatchIn(InterpreterWiki.inlineToHtmlString(s"[schema:$name]"))
          .map(_.group(1))
      }.toSet
      val rules = """&\.(schema-[a-z0-9-]+)::before""".r
        .findAllMatchIn(Files.readString(Paths.get("app", "assets", "wiki.less")))
        .map(_.group(1))
        .toSeq
      assertEquals(rules.contains("schema-movie"), true)
      assertEquals(rules.filterNot(written.contains), Seq())
    }; testSchemaIconsAreForClassesThereAre()

    // A sparkline in a cell is drawn there, and it does not make its column numeric: the column
    // of a trend is not a number to right-align, bar or sort by.
    def testSparklineInTableCell(): Unit = {
      val html = Interpreters.toHtmlString("#!Table tsv 1\nName\tTrend\nA\t[[Sparkline(1 3 2)]]\nB\t[[Sparkline(2 2 5)]]")
      assertEquals("""<svg class="MacroSparkline"""".r.findAllMatchIn(html).size, 2)
      assertEquals(html.contains("numeric"), false)
    }; testSparklineInTableCell()

    // A page's text -- what its description, its link preview and its similar-pages terms are made
    // from -- leaves out the contents list drawn over a page of seven or more headings. Until
    // 2026-11-21 the text began with every heading title in a row.
    def testTextLeavesOutTheContents(): Unit = {
      val page = "First sentence of the page.\n" + (1 to 7).map(i => s"== Heading$i\nBody $i.").mkString("\n")
      val text = Interpreters.toText(page)
      assertEquals(text.startsWith("First sentence of the page."), true)
      assertEquals("Heading1".r.findAllMatchIn(text).size, 1)
      // An author's own `toc` class around the whole page is not the contents list: the page's text stays.
      val wrapped = Interpreters.toText("#!var class toc\n" + page)
      assertEquals(wrapped.startsWith("First sentence of the page."), true)
    }; testTextLeavesOutTheContents()

    // A Copyable's value is in the page's text. It is drawn in a field, and a field's value is not
    // text, so until 2026-12-18 the text had the note of its copy button there instead. Nothing of
    // a Secret is text, in either way of writing one.
    def testTextOfCopyableAndSecret(): Unit = {
      assertEquals(Interpreters.toText("Run ``npm test`` first, then [[Copyable(sbt test)]]."), "Run npm test first, then sbt test.")
      val withSecrets = Interpreters.toText("The key is s``hunter2`` or [[Secret(swordfish)]], and the host ``db.example``.")
      assertEquals(Seq("hunter2", "swordfish", "Copied").filter(withSecrets.contains), Seq())
      assertEquals(withSecrets.contains("the host db.example."), true)
    }; testTextOfCopyableAndSecret()

    // What a shared link, a search result and a link's preview say of a page: its text, without what
    // is there to be pressed or to find one's way by. The words for similar pages keep that.
    def testSnippet(): Unit = {
      def said(content: String): String = Interpreters.toSnippet(content)
      assertEquals(said("Before.\n[[[#!Graph\na->b\n]]]\nAfter."), "Before. After.")
      assertEquals(Interpreters.toText("Before.\n[[[#!Graph\na->b\n]]]\nAfter.").contains("1.0x"), true)
      assertEquals(said("Before.\n[[[#!Mermaid\ngraph TD; A-->B\n]]]\nAfter."), "Before. After.")
      assertEquals(said("Before.\n[[RecentChanges]]\n[[WikiStatistics]]\n[[Calendar(2026-12)]]\n[[NavigationYear(2026)]]\n[[NavigationYearMonth(2026-12)]]\nAfter."), "Before. After.")

      // A day's page is like its neighbours by the dates around it, and says none of them.
      val day = "[[DayHeader(2026-12-25)]]\nAte noodles."
      assertEquals(said(day), "2026-12-25 Fri Ate noodles.")
      assertEquals(Interpreters.toText(day).contains("2026-12-24"), true)

      // The notes under a slide are its speaker's.
      assertEquals(said("#!Slide\n= Title\nshown\n???\nfor the speaker\n----\nplain"), "Title shown plain")

      // The page's name stands over these words wherever they are shown; this page is UnitTest.
      assertEquals(said("= UnitTest\nIts text."), "Its text.")
      assertEquals(said("= Unit test\nIts text.\n= UnitTest\nMore."), "Its text. UnitTest More.")
      assertEquals(said("= Tests\nIts text."), "Tests Its text.")
      assertEquals(logics.wikis.PageLogic.extractDescription("= UnitTest\n"), None)

      // Of a page that is a name and an infobox, a link's preview says what the infobox does; until
      // 2026-12-27 it said the name, which is over it anyway.
      val person = "[[[#!Schema Person\nname\tAda\n]]]\n= UnitTest"
      assertEquals(logics.wikis.PageLogic.extractDescription(person), None)
      assertEquals(logics.wikis.PageLogic.previewText(person), "Person Name Ada")
    }; testSnippet()

    // A board in a few words: its lists and their cards, as its script shows them.
    def testSnippetOfABoard(): Unit = {
      val board =
        """[[[#!Kanban
          |a line before the first list
          |==== no list yet
          |=== Doing
          |==== Pictures ==== #c1 .wide
          |===== Description
          |Of the front page.
          |==== like a card's
          |===== Property
          | * Creator: [User:Ada]
          |===== Activity
          | * [User:Ada] [2026-12-27]T00:00:00Z
          |  * Card Add - ["#c1" Pictures]
          |==== Prices
          |=== Later
          |=== Done
          |==== Colours & [Fonts] ==== #c3
          |]]]""".stripMargin
      assertEquals(Interpreters.toSnippet(s"Before.\n$board\nAfter."), "Before. Doing: Pictures, Prices · Done: Colours & [Fonts] After.")
      assertEquals(Interpreters.toSnippet("Before.\n[[[#!Kanban\n=== Doing\n]]]\nAfter."), "Before. After.")
      assertEquals(Interpreters.toText(board).contains("Of the front page."), true)
    }; testSnippetOfABoard()

    // What a block holds is on the page as it is written, the lines that begin with a bar too, as a
    // shell's do. From 2026-04-27 to 12-27 a block lost those bars as it was put into the page, and
    // lost one more on a sheet of a #!Paper, on a slide and in an example.
    def testLinesThatBeginWithABar(): Unit = {
      val body = "cat log \\\n  | sort \\\n| uniq -c\n\t|| echo none\n|"
      def timesOnPage(page: String): Int =
        org.jsoup.Jsoup.parseBodyFragment(Interpreters.toHtmlString(page)).wholeText.split(java.util.regex.Pattern.quote(body), -1).length - 1

      Seq("", "#!Text", "#!Vim text", "#!Mermaid", "#!Math", "#!Html", "#!Kanban", "#!Gantt").foreach { named =>
        assertEquals(named -> timesOnPage(s"Before.\n[[[$named\n$body\n]]]\nAfter."), named -> 1)
      }
      val block = s"[[[#!Text\n$body\n]]]"
      Seq(
        s"#!Paper\n= Sheet\n$block" -> 1,
        s"#!Slide\n= Slide\n$block\n???\n$block" -> 2,
        s"[[[#!WikiSyntaxPreview Text\n$body\n]]]" -> 2,
      ).foreach { case (page, times) => assertEquals(page -> timesOnPage(page), page -> times) }
    }; testLinesThatBeginWithABar()

    // A section's Edit link, followed to the edit screen, opens that section and nothing else --
    // on a #!Paper page, where `#!Paper` and `#!var` are directive lines. Until 2026-11-21 those
    // lines were counted by the link and again by the edit screen: `== A` opened `== B`, and the
    // last section's link opened the whole page.
    def testSectionEditLinksOpenTheirSection(): Unit = {
      val page = "#!Paper\n#!var docId X\n= Title\nintro\n== A\na-body\n== B\nb-body"
      val html = Interpreters.toHtmlString(page)
      val ranges = """data-edit-link="[^"]*lineStart=(\d+)&(?:amp;)?lineEnd=(\d+)""".r.findAllMatchIn(html).map(m => (m.group(1).toInt, m.group(2).toInt)).toSeq.distinct
      val opened = ranges.map { case (start, end) => controllers.Wiki.partialEdit(page, Some(start), Some(end))._1 }
      assertEquals(opened.contains("== A\na-body"), true)
      assertEquals(opened.contains("== B\nb-body"), true)
      // A page without directives was always right, and stays so.
      val plain = "intro\n== A\na-body\n== B\nb-body"
      val plainRanges = """data-edit-link="[^"]*lineStart=(\d+)&(?:amp;)?lineEnd=(\d+)""".r.findAllMatchIn(Interpreters.toHtmlString(plain)).map(m => (m.group(1).toInt, m.group(2).toInt)).toSeq.distinct
      assertEquals(plainRanges.map { case (s, e) => controllers.Wiki.partialEdit(plain, Some(s), Some(e))._1 }.contains("== B\nb-body"), true)
      // A month page's link to a day page counts the day page's content lines the same way.
      val day = "#!read all\n[[DayHeader]]\nAte out.\n== Evening\nWent home."
      val body = logics.wikis.macros.MacroInlineDays.bodyOf(day)
      assertEquals(controllers.Wiki.partialEdit(day, Some(body.firstLine), Some(body.lineCount + 1))._1, "Ate out.\n== Evening\nWent home.")
    }; testSectionEditLinksOpenTheirSection()

    def testInterpreterTable(): Unit = {
      // Every sortable table with a header row carries the filter row's place (TablesorterMarkup).
      def ph(columns: Int): String = logics.wikis.TablesorterMarkup.filterRowPlaceholder(columns)
      assertEquals(ph(2), """<tr class="tablesorter-filter-row filterRowPlaceholder" aria-hidden="true"><td><input type="search" class="tablesorter-filter" readonly tabindex="-1"></td><td><input type="search" class="tablesorter-filter" readonly tabindex="-1"></td></tr>""")
      assertEquals(ph(0), "")
      assertEquals(Interpreters.toHtmlString("#!table tsv\na\tb"), <table class="InterpreterTable wikiTableSimple tablesorter"><tbody><tr><td><div><p>a</p></div></td><td><div><p>b</p></div></td></tr></tbody></table>.toString())
      assertEquals(Interpreters.toHtmlString("#!table\n#!tsv\na\tb"), <table class="InterpreterTable wikiTableSimple tablesorter"><tbody><tr><td><div><p>a</p></div></td><td><div><p>b</p></div></td></tr></tbody></table>.toString())
      assertEquals(Interpreters.toHtmlString("#!table tsv 1\na\tb"), <table class="InterpreterTable wikiTableSimple tablesorter"><thead><tr><th><div><p>a</p></div></th><th><div><p>b</p></div></th></tr>{scala.xml.Unparsed(ph(2))}</thead><tbody></tbody></table>.toString())
      assertEquals(Interpreters.toHtmlString("#!table tsv 0 1\na\tb"), <table class="InterpreterTable wikiTableSimple tablesorter"><tbody><tr><th><div><p>a</p></div></th><td><div><p>b</p></div></td></tr></tbody></table>.toString())

      assertEquals(Interpreters.toHtmlString("#!table tsv some classes\na\tb"), <table class="InterpreterTable wikiTableSimple tablesorter some classes"><tbody><tr><td><div><p>a</p></div></td><td><div><p>b</p></div></td></tr></tbody></table>.toString())
      assertEquals(Interpreters.toHtmlString("#!table tsv 1 some classes\na\tb"), <table class="InterpreterTable wikiTableSimple tablesorter some classes"><thead><tr><th><div><p>a</p></div></th><th><div><p>b</p></div></th></tr>{scala.xml.Unparsed(ph(2))}</thead><tbody></tbody></table>.toString())
      assertEquals(Interpreters.toHtmlString("#!table tsv 1 tablesorter\na\tb"), <table class="InterpreterTable wikiTableSimple tablesorter"><thead><tr><th><div><p>a</p></div></th><th><div><p>b</p></div></th></tr>{scala.xml.Unparsed(ph(2))}</thead><tbody></tbody></table>.toString())
      assertEquals(Interpreters.toHtmlString("#!table tsv 0 1 some classes\na\tb"), <table class="InterpreterTable wikiTableSimple tablesorter some classes"><tbody><tr><th><div><p>a</p></div></th><td><div><p>b</p></div></td></tr></tbody></table>.toString())
      assertEquals(Interpreters.toHtmlString("#!table tsv 1 some \"bad\" classes\na\tb"), <table class="InterpreterTable wikiTableSimple tablesorter some classes"><thead><tr><th><div><p>a</p></div></th><th><div><p>b</p></div></th></tr>{scala.xml.Unparsed(ph(2))}</thead><tbody></tbody></table>.toString())
      assertEquals(Interpreters.toHtmlString("#!table tsv 1 \"bad\"\na\tb"), <table class="InterpreterTable wikiTableSimple tablesorter"><thead><tr><th><div><p>a</p></div></th><th><div><p>b</p></div></th></tr>{scala.xml.Unparsed(ph(2))}</thead><tbody></tbody></table>.toString())
      assertEquals(Interpreters.toHtmlString("#!table csv\n\"a,b\",c"), <table class="InterpreterTable wikiTableSimple tablesorter"><tbody><tr><td><div><p>a,b</p></div></td><td><div><p>c</p></div></td></tr></tbody></table>.toString())

      // What a cell has to look like to be a number. The spellings are in a fixture that
      // test/table.number-contract.test.mjs also reads, to check that tablesorter's digit parser
      // -- which the header of a numeric column names -- reads each number the same way.
      import logics.wikis.interpreters.InterpreterTable.parseNumber
      val spellings = java.nio.file.Files.readString(java.nio.file.Paths.get("test/table-number-spellings.tsv")).split("\r?\n").toSeq
        .filterNot(line => line.isEmpty || line.startsWith("//"))
        .map(_.split("\t") match { case Array(spelling, value) => spelling -> (if (value == "none") None else Some(value.toDouble)) })
      assertEquals(spellings.exists(_._2.isDefined) && spellings.exists(_._2.isEmpty), true)
      spellings.foreach { case (spelling, value) => assertEquals(spelling -> parseNumber(spelling), spelling -> value) }
      // What a TSV line cannot carry, or carries badly: blanks around the number, nothing at all.
      assertEquals(parseNumber(" 42 "), Some(42.0))
      assertEquals(parseNumber(""), None)
      assertEquals(parseNumber(null), None)
      // Digits past what a Double holds read as infinity, which would make NaN bars; not a number.
      assertEquals(parseNumber("1" + "0" * 400), None)

      // A column whose body cells are all numbers is numeric: each cell says so, and its header
      // names tablesorter's digit parser, so the column sorts by value whatever its first cell
      // holds. Nothing else about the table changes -- same classes, same inner HTML.
      val headNameScore = """<thead><tr><th><div><p>Name</p></div></th><th class="numeric sorter-digit"><div><p>Score</p></div></th></tr>""" + ph(2) + """</thead>"""
      assertEquals(
        Interpreters.toHtmlString("#!table tsv 1\nName\tScore\nA\t10\nB\t2"),
        """<table class="InterpreterTable wikiTableSimple tablesorter">""" + headNameScore + """<tbody><tr><td><div><p>A</p></div></td><td class="numeric"><div><p>10</p></div></td></tr>""" + "\n" +
          """<tr><td><div><p>B</p></div></td><td class="numeric"><div><p>2</p></div></td></tr></tbody></table>"""
      )
      // One word among the numbers and the column is text; so is a Unicode minus.
      assertEquals(
        Interpreters.toHtmlString("#!table tsv 1\nName\tScore\nA\t10\nB\tten"),
        """<table class="InterpreterTable wikiTableSimple tablesorter"><thead><tr><th><div><p>Name</p></div></th><th><div><p>Score</p></div></th></tr>""" + ph(2) + """</thead><tbody><tr><td><div><p>A</p></div></td><td><div><p>10</p></div></td></tr>""" + "\n" +
          """<tr><td><div><p>B</p></div></td><td><div><p>ten</p></div></td></tr></tbody></table>"""
      )
      assertEquals(
        Interpreters.toHtmlString("#!table tsv 1\nName\tScore\nA\t10\nB\t−3"),
        """<table class="InterpreterTable wikiTableSimple tablesorter"><thead><tr><th><div><p>Name</p></div></th><th><div><p>Score</p></div></th></tr>""" + ph(2) + """</thead><tbody><tr><td><div><p>A</p></div></td><td><div><p>10</p></div></td></tr>""" + "\n" +
          """<tr><td><div><p>B</p></div></td><td><div><p>−3</p></div></td></tr></tbody></table>"""
      )
      // An empty cell, "-" and "n/a" are a spreadsheet's "no value": the column stays numeric and
      // they are right-aligned with it, but they get no bar -- and an empty data-text, so that
      // tablesorter counts them as empty and sorts them last. A column that opened with "n/a"
      // used to sort as text.
      assertEquals(
        Interpreters.toHtmlString("#!table tsv 1 bar=2\nName\tScore\nA\t10\nB\t-\nC\tn/a\nD\t\nE\t#N/A"),
        """<table class="InterpreterTable wikiTableSimple tablesorter">""" + headNameScore + """<tbody><tr><td><div><p>A</p></div></td><td class="numeric dataBar" style="--bar-start:0.0%;--bar-end:100.0%"><div><p>10</p></div></td></tr>""" + "\n" +
          """<tr><td><div><p>B</p></div></td><td class="numeric" data-text=""><div><p>-</p></div></td></tr>""" + "\n" +
          """<tr><td><div><p>C</p></div></td><td class="numeric" data-text=""><div><p>n/a</p></div></td></tr>""" + "\n" +
          """<tr><td><div><p>D</p></div></td><td class="numeric" data-text=""><div></div></td></tr>""" + "\n" +
          """<tr><td><div><p>E</p></div></td><td class="numeric" data-text=""><div><p>#N/A</p></div></td></tr></tbody></table>"""
      )
      // A header column is a header whatever it holds; the body cell beside it is still judged.
      assertEquals(
        Interpreters.toHtmlString("#!table tsv 0 1\n1\t2"),
        """<table class="InterpreterTable wikiTableSimple tablesorter"><tbody><tr><th><div><p>1</p></div></th><td class="numeric"><div><p>2</p></div></td></tr></tbody></table>"""
      )
      // Every header-row cell of a numeric column names the parser -- tablesorter reads the
      // bottom header row -- and a header column's cells, in body rows, stay plain.
      assertEquals(
        Interpreters.toHtmlString("#!table tsv 2 1\nYear\tScore\n-\tpoints\n2024\t10\n2025\t2"),
        """<table class="InterpreterTable wikiTableSimple tablesorter"><thead><tr><th><div><p>Year</p></div></th><th class="numeric sorter-digit"><div><p>Score</p></div></th></tr>""" + "\n" +
          """<tr><th><div><p>-</p></div></th><th class="numeric sorter-digit"><div><p>points</p></div></th></tr>""" + ph(2) + """</thead><tbody><tr><th><div><p>2024</p></div></th><td class="numeric"><div><p>10</p></div></td></tr>""" + "\n" +
          """<tr><th><div><p>2025</p></div></th><td class="numeric"><div><p>2</p></div></td></tr></tbody></table>"""
      )

      // bar= draws Excel's default data bar: from zero, in proportion, with the zero axis shared
      // by the column when it has a negative value -- -5 against 10 puts the axis at a third.
      val barred = """<table class="InterpreterTable wikiTableSimple tablesorter">""" + headNameScore + """<tbody><tr><td><div><p>A</p></div></td><td class="numeric dataBar axis" style="--bar-start:33.3%;--bar-end:100.0%"><div><p>10</p></div></td></tr>""" + "\n" +
        """<tr><td><div><p>B</p></div></td><td class="numeric dataBar negative axis" style="--bar-start:0.0%;--bar-end:33.3%"><div><p>-5</p></div></td></tr></tbody></table>"""
      assertEquals(Interpreters.toHtmlString("#!table tsv 1 bar=2\nName\tScore\nA\t10\nB\t-5"), barred)
      // By header text too, and the key case aside -- and bar= is an option, not a class, while
      // the words around it still are.
      assertEquals(Interpreters.toHtmlString("#!table tsv 1 bar=score\nName\tScore\nA\t10\nB\t-5"), barred)
      assertEquals(Interpreters.toHtmlString("#!table tsv 1 Bar=2\nName\tScore\nA\t10\nB\t-5"), barred)
      assertEquals(Interpreters.toHtmlString("#!table tsv 1 compact bar=2\nName\tScore\nA\t10\nB\t-5"), barred.replace("tablesorter\"", "tablesorter compact\""))
      // A header that is a number names its column once the number names no position.
      assertEquals(
        Interpreters.toHtmlString("#!table tsv 1 bar=2024\nItem\t2024\nA\t10\nB\t-5"),
        barred.replace("<p>Name</p>", "<p>Item</p>").replace("<p>Score</p>", "<p>2024</p>")
      )
      // Only the first header row names a column; the second row's text names nothing.
      assertEquals(
        Interpreters.toHtmlString("#!table tsv 2 bar=points\nName\tScore\n-\tpoints\nA\t10"),
        """<table class="InterpreterTable wikiTableSimple tablesorter">""" + headNameScore.replace("</tr>" + ph(2), "</tr>\n<tr><th><div><p>-</p></div></th><th class=\"numeric sorter-digit\"><div><p>points</p></div></th></tr>" + ph(2)) +
          """<tbody><tr><td><div><p>A</p></div></td><td class="numeric"><div><p>10</p></div></td></tr></tbody></table>"""
      )
      // Naming a text column, a column that is not there, or a number no Int holds draws nothing
      // and breaks nothing.
      assertEquals(
        Interpreters.toHtmlString("#!table tsv 1 bar=1,9,99999999999\nName\tScore\nA\t10"),
        """<table class="InterpreterTable wikiTableSimple tablesorter">""" + headNameScore + """<tbody><tr><td><div><p>A</p></div></td><td class="numeric"><div><p>10</p></div></td></tr></tbody></table>"""
      )
      // A unit on the number is the habit of Korean tables; the bar reads the number under it.
      assertEquals(
        Interpreters.toHtmlString("#!table tsv 1 bar=2\n품목\t가격\n가\t1,200원\n나\t300원"),
        """<table class="InterpreterTable wikiTableSimple tablesorter"><thead><tr><th><div><p>품목</p></div></th><th class="numeric sorter-digit"><div><p>가격</p></div></th></tr>""" + ph(2) + """</thead><tbody><tr><td><div><p>가</p></div></td><td class="numeric dataBar" style="--bar-start:0.0%;--bar-end:100.0%"><div><p>1,200원</p></div></td></tr>""" + "\n" +
          """<tr><td><div><p>나</p></div></td><td class="numeric dataBar" style="--bar-start:0.0%;--bar-end:25.0%"><div><p>300원</p></div></td></tr></tbody></table>"""
      )
      // bar=all: every numeric column, each on its own scale. Thousands separators and percent
      // signs are read as the sheet meant them. A repeated value still runs from zero, so it fills
      // its bar; a column of zeros has no range and gets none.
      assertEquals(
        Interpreters.toHtmlString("#!table tsv 1 bar=all\nMonth\tRevenue\tChange\tFlat\tZero\nJan\t65,438,723\t8%\t5\t0\nFeb\t119,526,353\t-8%\t5\t0"),
        """<table class="InterpreterTable wikiTableSimple tablesorter"><thead><tr><th><div><p>Month</p></div></th><th class="numeric sorter-digit"><div><p>Revenue</p></div></th><th class="numeric sorter-digit"><div><p>Change</p></div></th><th class="numeric sorter-digit"><div><p>Flat</p></div></th><th class="numeric sorter-digit"><div><p>Zero</p></div></th></tr>""" + ph(5) + """</thead><tbody>""" +
          """<tr><td><div><p>Jan</p></div></td><td class="numeric dataBar" style="--bar-start:0.0%;--bar-end:54.7%"><div><p>65,438,723</p></div></td><td class="numeric dataBar axis" style="--bar-start:50.0%;--bar-end:100.0%"><div><p>8%</p></div></td><td class="numeric dataBar" style="--bar-start:0.0%;--bar-end:100.0%"><div><p>5</p></div></td><td class="numeric"><div><p>0</p></div></td></tr>""" + "\n" +
          """<tr><td><div><p>Feb</p></div></td><td class="numeric dataBar" style="--bar-start:0.0%;--bar-end:100.0%"><div><p>119,526,353</p></div></td><td class="numeric dataBar negative axis" style="--bar-start:0.0%;--bar-end:50.0%"><div><p>-8%</p></div></td><td class="numeric dataBar" style="--bar-start:0.0%;--bar-end:100.0%"><div><p>5</p></div></td><td class="numeric"><div><p>0</p></div></td></tr></tbody></table>"""
      )
      // bar=all means every numeric column, and a unit makes "1월" a number, so a month column
      // is one of them and gets bars scaled 1..n. The page's own example therefore makes the
      // month column a header column (tsv 1 1). A rule that skips 1..n columns was considered
      // and refused: the first semantic guess in a syntactic design, and one that flips when a
      // row is deleted.
      assertEquals(
        Interpreters.toHtmlString("#!table tsv 1 bar=all\n월\t매출\n1월\t100\n2월\t50"),
        """<table class="InterpreterTable wikiTableSimple tablesorter"><thead><tr><th class="numeric sorter-digit"><div><p>월</p></div></th><th class="numeric sorter-digit"><div><p>매출</p></div></th></tr>""" + ph(2) + """</thead><tbody><tr><td class="numeric dataBar" style="--bar-start:0.0%;--bar-end:50.0%"><div><p>1월</p></div></td><td class="numeric dataBar" style="--bar-start:0.0%;--bar-end:100.0%"><div><p>100</p></div></td></tr>""" + "\n" +
          """<tr><td class="numeric dataBar" style="--bar-start:0.0%;--bar-end:100.0%"><div><p>2월</p></div></td><td class="numeric dataBar" style="--bar-start:0.0%;--bar-end:50.0%"><div><p>50</p></div></td></tr></tbody></table>"""
      )
      assertEquals(
        Interpreters.toHtmlString("#!table tsv 1 1 bar=all\n월\t매출\n1월\t100\n2월\t50"),
        """<table class="InterpreterTable wikiTableSimple tablesorter"><thead><tr><th><div><p>월</p></div></th><th class="numeric sorter-digit"><div><p>매출</p></div></th></tr>""" + ph(2) + """</thead><tbody><tr><th><div><p>1월</p></div></th><td class="numeric dataBar" style="--bar-start:0.0%;--bar-end:100.0%"><div><p>100</p></div></td></tr>""" + "\n" +
          """<tr><th><div><p>2월</p></div></th><td class="numeric dataBar" style="--bar-start:0.0%;--bar-end:50.0%"><div><p>50</p></div></td></tr></tbody></table>"""
      )
      // The axis class is for a column that holds both signs: an all-positive column (Revenue
      // above) and an all-negative one carry none -- the line would sit on the cell's edge.
      assertEquals(
        Interpreters.toHtmlString("#!table tsv 1 bar=2\nName\tScore\nA\t-10\nB\t-5"),
        """<table class="InterpreterTable wikiTableSimple tablesorter">""" + headNameScore + """<tbody><tr><td><div><p>A</p></div></td><td class="numeric dataBar negative" style="--bar-start:0.0%;--bar-end:100.0%"><div><p>-10</p></div></td></tr>""" + "\n" +
          """<tr><td><div><p>B</p></div></td><td class="numeric dataBar negative" style="--bar-start:50.0%;--bar-end:100.0%"><div><p>-5</p></div></td></tr></tbody></table>"""
      )

      // From here on only the numeric body cells matter, in row order: the classes after
      // "numeric", and the bar's two ends when there is one. The markup around them is the same
      // as above.
      val regexNumericTd = """<td class="numeric([^"]*)"(?: style="--bar-start:([^;]+);--bar-end:([^"]+)")?""".r
      def bars(shebang: String, body: String): Seq[String] =
        regexNumericTd.findAllMatchIn(Interpreters.toHtmlString(s"#!table tsv 1 $shebang\n$body")).map(m =>
          (m.group(1).trim + Option(m.group(2)).map(start => s" $start-${m.group(3)}").getOrElse("")).trim
        ).toSeq
      val ratios = "Name\tShare\nA\t27%\nB\t10%"
      // The values' own scale fills the cell with the largest; the author's range does not.
      assertEquals(bars("bar=2", ratios), Seq("dataBar 0.0%-100.0%", "dataBar 0.0%-37.0%"))
      assertEquals(bars("bar=2:0:100", ratios), Seq("dataBar 0.0%-27.0%", "dataBar 0.0%-10.0%"))
      // The bounds are read like cells, so a percent sign changes nothing; all takes a range too.
      assertEquals(bars("bar=2:0:100%", ratios), bars("bar=2:0:100", ratios))
      assertEquals(bars("bar=all:0:100", ratios), bars("bar=2:0:100", ratios))
      assertEquals(bars("bar=share:0:100", ratios), bars("bar=2:0:100", ratios))
      // A range above zero starts at its low end; values outside stop at the edge.
      assertEquals(bars("bar=2:50:100", "Name\tScore\nA\t75\nB\t30\nC\t120"), Seq("dataBar 0.0%-50.0%", "dataBar 0.0%-0.0%", "dataBar 0.0%-100.0%"))
      // A range across zero has the axis wherever zero is in it, whatever the values hold.
      assertEquals(bars("bar=2:-50:50", "Name\tScore\nA\t10\nB\t25"), Seq("dataBar axis 50.0%-60.0%", "dataBar axis 50.0%-75.0%"))
      assertEquals(bars("bar=2:-50:50", "Name\tScore\nA\t10\nB\t-25"), Seq("dataBar axis 50.0%-60.0%", "dataBar negative axis 25.0%-50.0%"))
      // Low not below high draws nothing, and wins over a plain mention of the same column.
      assertEquals(bars("bar=2:5:5", ratios), Seq("", ""))
      assertEquals(bars("bar=2:100:0", ratios), Seq("", ""))
      assertEquals(bars("bar=2,2:5:5", ratios), Seq("", ""))
      // Two numbers after a colon are a range only as the last two fields; one is not.
      assertEquals(bars("bar=2:100", ratios), Seq("", ""))

      // A span of columns shares one scale, as Excel's one rule over one range: 2024 and 2025
      // side by side compare honestly only when 40 is the far end for both.
      val years = "Name\t2024\t2025\nA\t10\t20\nB\t5\t40"
      assertEquals(bars("bar=2,3", years), Seq("dataBar 0.0%-100.0%", "dataBar 0.0%-50.0%", "dataBar 0.0%-50.0%", "dataBar 0.0%-100.0%"))
      assertEquals(bars("bar=2-3", years), Seq("dataBar 0.0%-25.0%", "dataBar 0.0%-50.0%", "dataBar 0.0%-12.5%", "dataBar 0.0%-100.0%"))
      // Named twice, the span's scale wins whichever comes first; a range of the author's wins over both.
      assertEquals(bars("bar=2,2-3", years), bars("bar=2-3", years))
      assertEquals(bars("bar=2-3,2", years), bars("bar=2-3", years))
      assertEquals(bars("bar=2-3,3:0:80", years), Seq("dataBar 0.0%-25.0%", "dataBar 0.0%-25.0%", "dataBar 0.0%-12.5%", "dataBar 0.0%-50.0%"))
      // A span with a range puts all its columns on that range.
      assertEquals(bars("bar=2-3:0:80", years), Seq("dataBar 0.0%-12.5%", "dataBar 0.0%-25.0%", "dataBar 0.0%-6.3%", "dataBar 0.0%-50.0%"))
      // The text column inside a span takes no part in the scale.
      assertEquals(bars("bar=1-3", years), bars("bar=2-3", years))
      // A span whose ends are not both positions, low to high, is header text.
      assertEquals(bars("bar=3-2", years), Seq("", "", "", ""))
      assertEquals(bars("bar=2-9", years), Seq("", "", "", ""))
      assertEquals(bars("bar=2024-25", "Name\t2024-25\nA\t10\nB\t5"), Seq("dataBar 0.0%-100.0%", "dataBar 0.0%-50.0%"))

      // heat= names columns as bar= does; each numeric body cell gives its classes after
      // "numeric" and its --heat, when it has one.
      val regexStyledTd = """<td class="numeric([^"]*)"(?: style="([^"]*)")?""".r
      def heats(shebang: String, body: String): Seq[String] =
        regexStyledTd.findAllMatchIn(Interpreters.toHtmlString(s"#!table tsv 1 $shebang\n$body")).map(m =>
          (m.group(1).trim + Option(m.group(2)).toSeq.flatMap(_.split(";")).collect { case s"--heat:$v" => s" $v" }.mkString).trim
        ).toSeq
      // Not from zero, as a bar is: from the column's smallest value to its largest, so 92..98
      // shows its spread. A placeholder gets nothing.
      assertEquals(heats("heat=2", "Name\tScore\nA\t92\nB\t95\nC\t98\nD\t-"), Seq("heat 0.000", "heat 0.500", "heat 1.000", ""))
      // A range of the author's, read like cells; values outside stop at its ends.
      assertEquals(heats("heat=2:0:100%", "Name\tShare\nA\t27%\nB\t120%"), Seq("heat 0.270", "heat 1.000"))
      // A span shares one scale; all is each on its own.
      assertEquals(heats("heat=2-3", years), Seq("heat 0.143", "heat 0.429", "heat 0.000", "heat 1.000"))
      assertEquals(heats("heat=all", years), Seq("heat 1.000", "heat 0.000", "heat 0.000", "heat 1.000"))
      // One repeated value has no range, and a reversed range draws nothing.
      assertEquals(heats("heat=2", "Name\tScore\nA\t5\nB\t5"), Seq("", ""))
      assertEquals(heats("heat=2:100:0", ratios), Seq("", ""))
      // Negative values are only the low end of the range; the sign means nothing to a colour.
      assertEquals(heats("heat=2", "Name\tScore\nA\t-10\nB\t10"), Seq("heat 0.000", "heat 1.000"))
      // With a bar on the same column, both go on the cell, the bar first; the key case aside.
      assertEquals(
        Interpreters.toHtmlString("#!table tsv 1 bar=2 Heat=2\nName\tScore\nA\t10\nB\t-5"),
        barred
          .replace("""dataBar axis" style="--bar-start:33.3%;--bar-end:100.0%"""", """dataBar axis heat" style="--bar-start:33.3%;--bar-end:100.0%;--heat:1.000"""")
          .replace("""dataBar negative axis" style="--bar-start:0.0%;--bar-end:33.3%"""", """dataBar negative axis heat" style="--bar-start:0.0%;--bar-end:33.3%;--heat:0.000"""")
      )

      // tag= names columns as bar= does, and each cell says its tone, or the hue its word gives.
      // Whole words, case aside: 충족기재 is not 충족. A placeholder gets no chip.
      val regexTd = """<td( class="[^"]*")?( data-text="")?( style="[^"]*")?>""".r
      // The body's cells: the head carries the filter row's place, whose cells are <td> too.
      def tds(shebang: String, body: String): Seq[String] = {
        val html = Interpreters.toHtmlString(s"#!table tsv 1 $shebang\n$body")
        regexTd.findAllMatchIn(html.substring(html.indexOf("<tbody>"))).map(_.matched).toSeq
      }
      val checklist = "No\tItem\tResult\n1\tA\t충족\n2\tB\t보강\n3\tC\t취약\n4\tD\t예외\n5\tE\t운영\n6\tF\t충족기재\n7\tG\tOK\n8\tH\t-"
      assertEquals(tds("tag=Result", checklist).grouped(3).map(_.last).toSeq, Seq(
        """<td class="tag good">""", """<td class="tag warn">""", """<td class="tag bad">""", """<td class="tag muted">""",
        """<td class="tag" style="--tag-hue:240">""", """<td class="tag" style="--tag-hue:195">""", """<td class="tag good">""", "<td>",
      ))
      assertEquals(tds("tag=3", checklist), tds("tag=Result", checklist))
      // all names nothing: it would chip every column of prose.
      assertEquals(tds("tag=all", checklist).toSet, Set("<td>", """<td class="numeric">"""))
      // A numeric column keeps its class and its bar, the tag after them.
      assertEquals(tds("tag=2 bar=2", "Path\tStatus\n/\t200\n/x\t404"), Seq(
        "<td>", """<td class="numeric dataBar tag" style="--bar-start:0.0%;--bar-end:49.5%;--tag-hue:285">""",
        "<td>", """<td class="numeric dataBar tag" style="--bar-start:0.0%;--bar-end:100.0%;--tag-hue:195">""",
      ))

      // good=, warn=, bad=, muted= (2027-01-02): the table's own words, a chip of that tone wherever a cell
      // is one of them, whole and case aside. They name no column, and no other cell is a chip for them.
      val marks = "\tA\tB\tC\n이력\tO\t△\t비교\n댓글\tX\to\t—\n글\tOX\tO 와 X\t"
      assertEquals(tds("1 good=O warn=△ bad=X", marks), Seq(
        """<td class="tag good">""", """<td class="tag warn">""", "<td>",
        """<td class="tag bad">""", """<td class="tag good">""", "<td>",
        "<td>", "<td>", "<td>",
      ))
      // Several words to a tone, the key case aside; a header cell is no chip, in a row or in a column.
      assertEquals(tds("1 Good=O,됨 MUTED=—", "\tA\tB\nO\t됨\t—"), Seq("""<td class="tag good">""", """<td class="tag muted">"""))
      assert(!Interpreters.toHtmlString("#!table tsv 1 1 good=O\nO\tO\nO\t비교").contains("""class="tag"""))
      // In a tag= column the table's word is the tone, whatever the list says of it; the rest are as tag= has them.
      assertEquals(tds("tag=2 bad=OK", "No\tResult\n1\tOK\n2\t충족\n3\t운영"), Seq(
        "<td>", """<td class="tag bad">""", "<td>", """<td class="tag good">""", "<td>", """<td class="tag" style="--tag-hue:240">""",
      ).map(_.replace("<td>", """<td class="numeric">""")))
      // A word named twice has the later tone; a key that is no tone is no option and no class.
      assertEquals(tds("good=O bad=O", "A\nO"), Seq("""<td class="tag bad">"""))
      assertEquals(tds("fine=O", "A\nO"), Seq("<td>"))
    }; testInterpreterTable()

    def testInterpreterWiki(): Unit = {
      import models.tables.CalculatedLink

      assertEquals(InterpreterWiki.name, "Wiki")

      assertEquals(InterpreterWiki.inlineToHtmlString("""http://a.com"""), """<a href="http://a.com" target="_blank" rel="noopener">http://a.com</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""http://a.com$"""), """<a href="http://a.com$" target="_blank" rel="noopener">http://a.com$</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""http://a.com/some$thing"""), """<a href="http://a.com/some$thing" target="_blank" rel="noopener">http://a.com/some$thing</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""[http://a.com]"""), """<a href="http://a.com" target="_blank" rel="noopener">http://a.com</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""[http://a.com a com]"""), """<a href="http://a.com" target="_blank" rel="noopener">a com</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""[FrontPage]"""), """<a href="/w/FrontPage">FrontPage</a>""")
      // Since 2026-09-14 the space is part of the name, and a label comes after a pipe.
      assertEquals(InterpreterWiki.inlineToHtmlString("""[FrontPage Alias]"""), """<a href="/w/FrontPage%20Alias" class="missing" rel="nofollow">FrontPage Alias</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""[FrontPage|Alias]"""), """<a href="/w/FrontPage">Alias</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""[wiki:FrontPage]"""), """<a href="/w/FrontPage">FrontPage</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""[wiki:FrontPage Alias]"""), """<a href="/w/FrontPage">Alias</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""["Some Page"]"""), """<a href="/w/Some%20Page" class="missing" rel="nofollow">Some Page</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""["Some Page" Alias]"""), """<a href="/w/Some%20Page" class="missing" rel="nofollow">Alias</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""[schema:Schema]"""), """<a href="/w/schema:Schema" class="schema schema-link schema-schema">Schema</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""[schema:Movie]"""), """<a href="/w/schema:Movie" class="schema schema-link schema-movie">Movie</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""[schema:Schema Alias]"""), """<a href="/w/schema:Schema" class="schema schema-link schema-schema">Alias</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""["schema:Schema"]"""), """<a href="/w/schema:Schema" class="schema schema-link schema-schema">Schema</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""["schema:Schema" Alias]"""), """<a href="/w/schema:Schema" class="schema schema-link schema-schema">Alias</a>""")

      assertEquals(InterpreterWiki.inlineToHtmlString("""http://a.com/$   [http://a.com]  [http://a.com a com]"""), """<a href="http://a.com/$" target="_blank" rel="noopener">http://a.com/$</a>   <a href="http://a.com" target="_blank" rel="noopener">http://a.com</a>  <a href="http://a.com" target="_blank" rel="noopener">a com</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""http://a.com/some$thing   [http://a.com]  [http://a.com a com]"""), """<a href="http://a.com/some$thing" target="_blank" rel="noopener">http://a.com/some$thing</a>   <a href="http://a.com" target="_blank" rel="noopener">http://a.com</a>  <a href="http://a.com" target="_blank" rel="noopener">a com</a>""")

      assertEquals(InterpreterWiki.inlineToHtmlString("""\http://a.com"""), "http://a.com")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\http://a.com$"""), "http://a.com$")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\http://a.com/some$thing"""), "http://a.com/some$thing")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\[http://a.com]"""), "[http://a.com]")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\[http://a.com a com]"""), "[http://a.com a com]")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\[FrontPage]"""), "[FrontPage]")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\[FrontPage Alias]"""), "[FrontPage Alias]")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\[wiki:FrontPage]"""), "[wiki:FrontPage]")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\[wiki:FrontPage Alias]"""), "[wiki:FrontPage Alias]")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\[wiki:FrontPage]"""), "[wiki:FrontPage]")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\[wiki:FrontPage Alias]"""), "[wiki:FrontPage Alias]")

      assertEquals(InterpreterWiki.inlineToHtmlString("""\\http://a.com"""), """\\<a href="http://a.com" target="_blank" rel="noopener">http://a.com</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\\http://a.com$"""), """\\<a href="http://a.com$" target="_blank" rel="noopener">http://a.com$</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\\http://a.com/some$thing"""), """\\<a href="http://a.com/some$thing" target="_blank" rel="noopener">http://a.com/some$thing</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\\[http://a.com]"""), """\\<a href="http://a.com" target="_blank" rel="noopener">http://a.com</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\\[http://a.com a com]"""), """\\<a href="http://a.com" target="_blank" rel="noopener">a com</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\\[FrontPage]"""), """\\<a href="/w/FrontPage">FrontPage</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\\[FrontPage Alias]"""), """\\<a href="/w/FrontPage%20Alias" class="missing" rel="nofollow">FrontPage Alias</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\\[wiki:FrontPage]"""), """\\<a href="/w/FrontPage">FrontPage</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\\[wiki:FrontPage Alias]"""), """\\<a href="/w/FrontPage">Alias</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\\["Some Page"]"""), """\\<a href="/w/Some%20Page" class="missing" rel="nofollow">Some Page</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\\["Some Page" Alias]"""), """\\<a href="/w/Some%20Page" class="missing" rel="nofollow">Alias</a>""")

      // A link is read from the line as it was written, before the line's `<` is escaped and its
      // bold, italic, underline and strike are drawn. Until 2026-12-05 it was read after them, from
      // what they had made of the line: a `<` in a link's words was escaped twice and shown as
      // `&lt;`, and a `__` or a `''` in an address or a name became a tag inside it.
      assertEquals(InterpreterWiki.inlineToHtmlString("""[FrontPage|a<b]"""), """<a href="/w/FrontPage">a&lt;b</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""[a<b]"""), """<a href="/w/a%3Cb" class="missing" rel="nofollow">a&lt;b</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""http://a.com/?q=<x> tail"""), """<a href="http://a.com/?q=&lt;x>" target="_blank" rel="noopener">http://a.com/?q=&lt;x&gt;</a> tail""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""http://a.com/__init__ tail"""), """<a href="http://a.com/__init__" target="_blank" rel="noopener">http://a.com/__init__</a> tail""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""[http://a.com/a__b__c label]"""), """<a href="http://a.com/a__b__c" target="_blank" rel="noopener">label</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""[snake__case__name]"""), """<a href="/w/snake__case__name" class="missing" rel="nofollow">snake__case__name</a>""")
      // A link's words are text: what is written is what is shown.
      assertEquals(InterpreterWiki.inlineToHtmlString("""[FrontPage|'''bold''' words]"""), """<a href="/w/FrontPage">'''bold''' words</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""[FrontPage|&lt;x&gt;]"""), """<a href="/w/FrontPage">&amp;lt;x&amp;gt;</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""text ''it'' [FrontPage|it''s] ''more''"""), """text <i>it</i> <a href="/w/FrontPage">it''s</a> <i>more</i>""")
      // What is drawn around a link is drawn as it was.
      assertEquals(InterpreterWiki.inlineToHtmlString("""'''[FrontPage]'''"""), """<b><a href="/w/FrontPage">FrontPage</a></b>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""''see [FrontPage|here]''"""), """<i>see <a href="/w/FrontPage">here</a></i>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""__under [FrontPage] line__"""), """<u>under <a href="/w/FrontPage">FrontPage</a> line</u>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""~~[FrontPage|gone]~~"""), """<s><a href="/w/FrontPage">gone</a></s>""")
      // A bare address too, which leaves the mark that closes around it (InterpreterWikiLinkSpec).
      assertEquals(InterpreterWiki.inlineToHtmlString("""~~http://a.com/~~ gone"""), """<s><a href="http://a.com/" target="_blank" rel="noopener">http://a.com/</a></s> gone""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""'''http://a.com'''"""), """<b><a href="http://a.com" target="_blank" rel="noopener">http://a.com</a></b>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""''see http://a.com''"""), """<i>see <a href="http://a.com" target="_blank" rel="noopener">http://a.com</a></i>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""a<b [FrontPage]"""), """a&lt;b <a href="/w/FrontPage">FrontPage</a>""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""\[a<b]"""), """[a&lt;b]""")
      assertEquals(InterpreterWiki.inlineToHtmlString("""[ ] todo [FrontPage]"""), """<input type="checkbox" disabled> todo <a href="/w/FrontPage">FrontPage</a>""")
      // The link drawn is the link stored: both are read from the line as written.
      assertEquals(InterpreterWiki.extractLinkMarkup("""[snake__case__name] [a<b]""").toList, Seq(AhaMarkLink("snake__case__name"), AhaMarkLink("a<b")))

      // An entry of the contents list is a link to its heading, written as one, so it goes where the
      // heading is whatever the title holds. Until 2026-12-05 the entry of `== a<b` went to
      // `#a&lt;b`, where nothing is, and the entry of a title with `__` in it likewise.
      {
        val html = InterpreterWiki.toHtmlString("== a<b\n== object.__init__\n== '''Bold''' one\n" + (4 to 7).map(i => s"== h$i").mkString("\n"))
        assertEquals(html.contains("""<h2 id="a&lt;b" """), true)
        assertEquals(html.contains("""<a href="#a&lt;b">a&lt;b</a>"""), true)
        assertEquals(html.contains("""<h2 id="object.__init__" """), true)
        assertEquals(html.contains("""<a href="#object.__init__">object.__init__</a>"""), true)
        assertEquals(html.contains("""<h2 id="'''Bold'''-one" """), true)
        assertEquals(html.contains("""<a href="#'''Bold'''-one">"""), true)
      }


      assertEquals(AhaMarkLink("""http://example.com""").toHtmlString(), """<a href="http://example.com" target="_blank" rel="noopener">http://example.com</a>""")
      assertEquals(AhaMarkLink("""AhaWiki""").toHtmlString(), """<a href="/w/AhaWiki">AhaWiki</a>""")
      assertEquals(AhaMarkLink("""#AhaWiki""").toHtmlString(), """<a href="#AhaWiki">#AhaWiki</a>""")
      assertEquals(AhaMarkLink("""?q=1""").toHtmlString(), """<a href="?q=1">?q=1</a>""")
      assertEquals(AhaMarkLink("""With:Colon""").toHtmlString(), """<a href="/w/With:Colon">With:Colon</a>""")
      assertEquals(AhaMarkLink("""With: Colon""").toHtmlString(), """<a href="/w/With:%20Colon">With: Colon</a>""")


      assertEquals(InterpreterWiki.extractLinkMarkup("""http://a.com""").toList, Seq(AhaMarkLink("""http://a.com""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""http://a.com$""").toList, Seq(AhaMarkLink("""http://a.com$""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""http://a.com/some$thing""").toList, Seq(AhaMarkLink("""http://a.com/some$thing""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""[http://a.com]""").toList, Seq(AhaMarkLink("""http://a.com""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""[http://a.com a com]""").toList, Seq(AhaMarkLink("""http://a.com""", """a com""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""[FrontPage]""").toList, Seq(AhaMarkLink("""FrontPage""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""[FrontPage Alias]""").toList, Seq(AhaMarkLink("""FrontPage Alias""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""[FrontPage|Alias]""").toList, Seq(AhaMarkLink("""FrontPage""", """Alias""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""[wiki:FrontPage]""").toList, Seq(AhaMarkLink("""wiki:FrontPage""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""[wiki:FrontPage Alias]""").toList, Seq(AhaMarkLink("""wiki:FrontPage""", """Alias""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""["Some Page"]""").toList, Seq(AhaMarkLink("""Some Page""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""["Some Page" Alias]""").toList, Seq(AhaMarkLink("""Some Page""", "Alias")))

      assertEquals(
        InterpreterWiki.extractLinkMarkup("""http://a.com/$   [http://a.com]  [http://a.com a com]""").toList,
        Seq(AhaMarkLink("""http://a.com/$"""), AhaMarkLink("""http://a.com"""), AhaMarkLink("""http://a.com""", """a com"""))
      )

      assertEquals(InterpreterWiki.extractLinkMarkup("""\http://a.com""").toList, Seq())
      assertEquals(InterpreterWiki.extractLinkMarkup("""\http://a.com$""").toList, Seq())
      assertEquals(InterpreterWiki.extractLinkMarkup("""\http://a.com/some$thing""").toList, Seq())
      assertEquals(InterpreterWiki.extractLinkMarkup("""\[http://a.com]""").toList, Seq())
      assertEquals(InterpreterWiki.extractLinkMarkup("""\[http://a.com a com]""").toList, Seq())
      assertEquals(InterpreterWiki.extractLinkMarkup("""\[FrontPage]""").toList, Seq())
      assertEquals(InterpreterWiki.extractLinkMarkup("""\[FrontPage Alias]""").toList, Seq())
      assertEquals(InterpreterWiki.extractLinkMarkup("""\[wiki:FrontPage]""").toList, Seq())
      assertEquals(InterpreterWiki.extractLinkMarkup("""\[wiki:FrontPage Alias]""").toList, Seq())
      assertEquals(InterpreterWiki.extractLinkMarkup("""\["SomePage"]""").toList, Seq())
      assertEquals(InterpreterWiki.extractLinkMarkup("""\["SomePage" Alias]""").toList, Seq())

      assertEquals(InterpreterWiki.extractLinkMarkup("""\\http://a.com""").toList, Seq(AhaMarkLink("""http://a.com""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""\\http://a.com$""").toList, Seq(AhaMarkLink("""http://a.com$""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""\\http://a.com/some$thing""").toList, Seq(AhaMarkLink("""http://a.com/some$thing""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""\\[http://a.com]""").toList, Seq(AhaMarkLink("""http://a.com""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""\\[http://a.com a com]""").toList, Seq(AhaMarkLink("""http://a.com""", """a com""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""\\[FrontPage]""").toList, Seq(AhaMarkLink("""FrontPage""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""\\[FrontPage Alias]""").toList, Seq(AhaMarkLink("""FrontPage Alias""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""\\[wiki:FrontPage]""").toList, Seq(AhaMarkLink("""wiki:FrontPage""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""\\[wiki:FrontPage Alias]""").toList, Seq(AhaMarkLink("""wiki:FrontPage""", """Alias""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""\\["SomePage"]""").toList, Seq(AhaMarkLink("""SomePage""")))
      assertEquals(InterpreterWiki.extractLinkMarkup("""\\["SomePage" Alias]""").toList, Seq(AhaMarkLink("""SomePage""", """Alias""")))

      assertEquals(InterpreterWiki.toSeqLink("[link]").toList, Seq(CalculatedLink("UnitTest", "link", "")))
      assertEquals(InterpreterWiki.toSeqLink("[link alias][b]").toList, Seq(CalculatedLink("UnitTest", "link alias", ""), CalculatedLink("UnitTest", "b", "")))
      assertEquals(InterpreterWiki.toSeqLink("[link|alias][b]").toList, Seq(CalculatedLink("UnitTest", "link", "alias"), CalculatedLink("UnitTest", "b", "")))

      // An anchor and a query point back at the page they are on, so neither is a link to a page.
      // Until 2026-10-03 the query was stored as one, to a page named "?q=10", and the
      // adjacent-pages graph asked /api/links for it and got a 404.
      assertEquals(InterpreterWiki.toSeqLink("[#section] [#section label] [?q=10] [?q=10 label] [b]").toList, Seq(CalculatedLink("UnitTest", "b", "")))
      // Written after wiki:, too. Until 2026-12-19 the check read the link as written, so
      // [wiki:#section] was stored as a link to a page named "#section".
      assertEquals(InterpreterWiki.toSeqLink("[wiki:#section] [wiki:#section label] [wiki:?q=10] [b]").toList, Seq(CalculatedLink("UnitTest", "b", "")))

      // A link to a place in another page, or with a query, is a link to that page. Until
      // 2026-12-19 what followed the name was stored with it, so a page's backlinks left such a link
      // out and the adjacent-pages graph drew a page of its own for it.
      assertEquals(InterpreterWiki.toSeqLink("[끄적끄적201008#D2010-08-14 2010-08-14]").toList, Seq(CalculatedLink("UnitTest", "끄적끄적201008", "2010-08-14")))
      assertEquals(InterpreterWiki.toSeqLink("[Page?revision=3]").toList, Seq(CalculatedLink("UnitTest", "Page", "")))
      assertEquals(InterpreterWiki.toSeqLink("#!redirect Page#section\n").toList, Seq(CalculatedLink("UnitTest", "Page", "redirect")))
      assertEquals(InterpreterWiki.toSeqLink("#!redirect Page\n").toList, Seq(CalculatedLink("UnitTest", "Page", "redirect")))

      // A link does not span lines, as the renderer draws it. An unclosed [ -- a half-open interval
      // in a note -- used to run to the next ] and become a link named after the text in between.
      assertEquals(InterpreterWiki.toSeqLink("index in [0, size) - half open\n\n== Counting ==\nsee [b]").toList, Seq(CalculatedLink("UnitTest", "b", "")))

      // Its table comes from the server in the box it scrolls in. Until 2026-12-27 js.js put the box
      // in once the page was drawn, and the table jumped up from under the contents to beside them.
      val preview = Interpreters.toHtmlString("#!WikiSyntaxPreview\na")
      assertEquals(preview.startsWith("<div class=\"wikiTableSimpleScroll\"><table class=\"wikiTableSimple wikiSyntax\">") -> preview.endsWith("</table></div>"), true -> true)

      // WikiSyntaxPreview draws its Preview side with the interpreter it names, so its links are
      // that interpreter's. A JavaScript example shown through Vim has none -- until 2026-10-03 the
      // body was read as wiki text whatever the name, and InterpreterVim's [...Array(1000).keys()]
      // was stored as a link to a page of that name.
      assertEquals(logics.wikis.interpreters.InterpreterWikiSyntaxPreview.toSeqLink("#!WikiSyntaxPreview Vim javascript\n[...Array(1000).keys()].slice(1)\n").toList, Seq())
      assertEquals(logics.wikis.interpreters.InterpreterWikiSyntaxPreview.toSeqLink("#!WikiSyntaxPreview\n[b]\n").toList, Seq(CalculatedLink("UnitTest", "b", "")))
      assertEquals(logics.wikis.interpreters.InterpreterWikiSyntaxPreview.toSeqLink("#!WikiSyntaxPreview Wiki\n[b]\n").toList, Seq(CalculatedLink("UnitTest", "b", "")))

      // A block with no #! line is drawn as text, so it has no links either, and its wrapper says
      // Text. Until 2026-10-03 its links were read as wiki markup -- the [options...] of a usage
      // line was stored as a link to a page of that name -- and the wrapper said Wiki. A block that
      // names Wiki still links.
      assertEquals(InterpreterWiki.toSeqLink("[[[\ncurl [options...] <url>\n]]]\nsee [b]").toList, Seq(CalculatedLink("UnitTest", "b", "")))
      assertEquals(InterpreterWiki.toSeqLink("[[[#!Wiki\n[b]\n]]]").toList, Seq(CalculatedLink("UnitTest", "b", "")))
      assertEquals(InterpreterWiki.toHtmlString("[[[\ncurl [options...] <url>\n]]]").contains("""class="InterpreterRenderMetaWrapper Text""""), true)

    }; testInterpreterWiki()

    def testInterpreterSchema(): Unit = {
      import models.tables.CalculatedSchemaOrg

      assertEquals(InterpreterSchema.name, "Schema")

      // A page's Article block is the page's own Article: view.scala.html folds what it writes into
      // the page-level Article (PageArticle), and the block writes no JSON-LD of its own. Until
      // 2026-11-16 both were written, under two @ids: two articles on one page.
      {
        import logics.wikis.PageArticle
        val page = "= T\n[[[#!Schema Article\nauthor\tAha00a\ndatePublished\t2019-12-28\n]]]\n[[[#!Schema Movie\nname\tX\n]]]\n"
        val properties = PageArticle.properties(page).get
        assertEquals((properties \ "@type").as[String], "Article")
        assertEquals((properties \ "datePublished").as[String], "2019-12-28")
        assertEquals((properties \ "@context").toOption, None)
        assertEquals((properties \ "@id").toOption, None)
        // A subclass is an Article too; another class is not.
        assertEquals(PageArticle.properties("[[[#!Schema TechArticle\nname\tT\n]]]").flatMap(p => (p \ "@type").asOpt[String]), Some("TechArticle"))
        assertEquals(PageArticle.properties("[[[#!Schema Movie\nname\tX\n]]]"), None)
        // Only the Movie writes its own JSON-LD.
        assertEquals("application/ld\\+json".r.findAllIn(InterpreterWiki.toHtmlString(page)).size, 1)
      }

      {
        import models.tables.CalculatedSchemaOrg
        val schemaMarkup =
          """#!Schema Person
            |name	KIM, Aha
            |url	https://aha00a.com
            |memberOf	AhariseNotExists""".stripMargin

        val wikiMarkup =
          s"""[[[$schemaMarkup
             |]]]""".stripMargin

        val currentPageUrl = s"https://${request.host}/w/UnitTest"
        val interpreted =
          s"""<div class="schema InterpreterSchema" style="--page-color: ${logics.PageColor.ClassColours("Person")}" data-page-color="${logics.PageColor.ClassColours("Person")}"><dl vocab="https://schema.org/" typeof="Person">
             |        <h5 class="schemaClassTitle">
             |          <a href="/w/schema:Person" class="schema schema-link schema-person">Person</a>
             |        </h5>
             |        <div class="schemaFields">
             |          <div class="schemaFieldRow">
             |                <dt class="schemaFieldKey">
             |                  <a href="/w/schema:name" title="The name of the item." class="">Name</a>
             |                </dt>
             |                <dd class="schemaFieldValue" property="name"><a href="/w/KIM,%20Aha" class="missing" rel="nofollow">KIM, Aha</a></dd>
             |              </div><div class="schemaFieldRow">
             |                <dt class="schemaFieldKey">
             |                  <a href="/w/schema:url" title="URL of the item." class="">Url</a>
             |                </dt>
             |                <dd class="schemaFieldValue" property="url"><a href="https://aha00a.com" target="_blank" rel="noopener">https://aha00a.com</a></dd>
             |              </div><div class="schemaFieldRow">
             |                <dt class="schemaFieldKey">
             |                  <a href="/w/schema:memberOf" title="An Organization (or ProgramMembership) to which this Person or Organization belongs." class="">Member Of</a>
             |                </dt>
             |                <dd class="schemaFieldValue" property="memberOf"><a href="/w/AhariseNotExists" class="missing" rel="nofollow">AhariseNotExists</a></dd>
             |              </div>
             |        </div>
             |      </dl><script type="application/ld+json">{"@context":"https://schema.org","@type":"Person","mainEntityOfPage":"$currentPageUrl","@id":"$currentPageUrl","name":"KIM, Aha","memberOf":"AhariseNotExists","url":"https://aha00a.com"}</script></div>""".stripMargin
        val interpretedWithWiki =
          s"""<div><div class="InterpreterRenderMetaWrapper Schema" style="position: relative;"
             |  data-edit-link="/w/UnitTest?action=edit&revision=0&lineStart=1&lineEnd=6"
             |  data-line-start="1"
             |  data-line-end="6"
             |  data-edit-title="Edit (r0, L1-L5)">
             |  <div class="InterpreterRenderContent">$interpreted</div>
             |</div></div>""".stripMargin

        assertEquals(InterpreterSchema.toHtmlString(schemaMarkup), interpreted)
        assertEquals(Interpreters.toHtmlString(wikiMarkup), interpretedWithWiki)

        val extractWordResult = Seq("Person", "Name", "KIM,", "Aha", "Url", "https://aha00a.com", "Member", "Of", "AhariseNotExists")
        assertEquals(Interpreters.toText(wikiMarkup).split(" ").toSeq, extractWordResult)

        assertEquals(InterpreterSchema.toSeqLink(schemaMarkup), Seq())
        assertEquals(Interpreters.toSeqLink(wikiMarkup), Seq())

        val extractSchemaResult = Seq(
          CalculatedSchemaOrg("UnitTest", "Person", "", "schema:Person"),
          CalculatedSchemaOrg("UnitTest", "Person", "name", "KIM, Aha"),
          CalculatedSchemaOrg("UnitTest", "Person", "memberOf", "AhariseNotExists")
        )
        assertEquals(InterpreterSchema.toSeqSchemaOrg(schemaMarkup), extractSchemaResult)
        assertEquals(Interpreters.toSeqSchemaOrg(wikiMarkup), extractSchemaResult)
      }

      // Where a work is set and where it was shot, when they agree, are one row whose title names
      // both and whose values each carry both properties; when they differ, two rows of one each.
      {
        def rows(markup: String) = org.jsoup.Jsoup.parse(InterpreterSchema.toHtmlString(markup)).select(".schemaFieldRow")
        val same = rows("#!Schema Movie\nname\tX\ncontentLocation\t부산광역시\nlocationCreated\t부산광역시")
        assertEquals(same.size, 2)
        assertEquals(same.get(1).select("dt").text, "Content Location / Location Created")
        assertEquals(same.get(1).select("dd[property]").eachAttr("property").toArray.toSeq, Seq("contentLocation locationCreated"))
        val differ = rows("#!Schema Movie\nname\tX\ncontentLocation\tWashington, D.C.\nlocationCreated\tBaltimore, Maryland")
        assertEquals(differ.size, 3)
        assertEquals(differ.select("dd[property]").eachAttr("property").toArray.toSeq, Seq("name", "contentLocation", "locationCreated"))
        // A country's code, or one of its parts', is a link to it and no map; a place's name is a map.
        val places = rows("#!Schema Movie\ncontentLocation\tKR\tUS-NY\tTokyo\tZZ")
        val placeValues = places.select("dd[property=contentLocation]").toArray.toSeq.map(_.asInstanceOf[org.jsoup.nodes.Element])
        assertEquals(placeValues.map(_.select("iframe").size), Seq(0, 0, 1, 1))
        assertEquals(placeValues.take(2).map(_.select("a").attr("href")), Seq("/w/KR", "/w/US-NY"))
        // Where it was shot is a place too, drawn the same way.
        val shot = rows("#!Schema Movie\nlocationCreated\tNew York City\tUS-NY").select("dd[property=locationCreated]").toArray.toSeq.map(_.asInstanceOf[org.jsoup.nodes.Element])
        assertEquals(shot.map(_.select("iframe").size), Seq(1, 0))
        // And each place property is stored as address does: a Korean value as each of its steps,
        // any other as written. Until 2026-12-20 only address and its kind were split.
        assertEquals(
          InterpreterSchema.toSeqSchemaOrg("#!Schema Movie\ncontentLocation\t충주 활옥동굴\nlocationCreated\t충주 활옥동굴\tNew York City").map(r => r.prop -> r.value),
          Seq("" -> "schema:Movie", "contentLocation" -> "충주", "contentLocation" -> "충주 활옥동굴", "locationCreated" -> "충주", "locationCreated" -> "충주 활옥동굴", "locationCreated" -> "New York City")
        )
      }

      // A value that is the page's own name is drawn bold rather than as a link to the page it is
      // on (AhaMarkLink), and as text. Until 2026-12-05 it was drawn as written: on a page named
      // `Jerry & Marge Go Large` the block failed where the name was read as XML, and on a page
      // whose name is markup the markup was drawn.
      {
        def drawnOn(page: String): String =
          Interpreters.toHtmlString(s"[[[#!Schema Movie\nname\t$page\n]]]\n[$page]")(contextWikiPage.push(page))

        val ampersand = drawnOn("Jerry & Marge Go Large")
        assertEquals(ampersand.contains("failed"), false)
        assertEquals(ampersand.contains("""<dd class="schemaFieldValue" property="name"><b>Jerry &amp; Marge Go Large</b></dd>"""), true)
        // The JSON-LD has the name itself; HtmlJson writes its `&` as an escape.
        assertEquals(ampersand.contains("\"name\":\"Jerry \\u0026 Marge Go Large\""), true)
        // The same link written in the page's text.
        assertEquals(ampersand.contains("<b>Jerry &amp; Marge Go Large</b></p>"), true)

        val markup = drawnOn("<i>Markup</i>")
        assertEquals(markup.contains("failed"), false)
        assertEquals(markup.contains("<i>Markup</i>"), false)
        assertEquals(markup.contains("""<dd class="schemaFieldValue" property="name"><b>&lt;i&gt;Markup&lt;/i&gt;</b></dd>"""), true)
        // In the page's text too: the link is read as written, so it is known for the page's own.
        assertEquals(markup.contains("<b>&lt;i&gt;Markup&lt;/i&gt;</b></p>"), true)
      }

      // A review's words are drawn as words. As a link, as every other value is, each went to a
      // list of the one page holding those words (2026-12-22, PageRating.reviewKeys).
      {
        val drawn = Interpreters.toHtmlString("[[[#!Schema Rating\nreviewBody\tSoup & dumplings\n]]]")(contextWikiPage)
        assertEquals(drawn.contains("failed"), false)
        assertEquals(drawn.contains("""<dd class="schemaFieldValue schemaFieldText" property="reviewBody">Soup &amp; dumplings</dd>"""), true)
        assertEquals(drawn.contains("\"reviewBody\":\"Soup \\u0026 dumplings\""), true)
      }

      // A day nobody wrote down is `?`: drawn as written, with no day page to go to, and not in the
      // JSON-LD. A restaurant that has gone out of business says so by it (2026-12-28).
      {
        val drawn = Interpreters.toHtmlString("[[[#!Schema Restaurant\nname\tGone\ndissolutionDate\t?\n]]]")(contextWikiPage)
        assertEquals(drawn.contains("failed"), false)
        assertEquals(drawn.contains("""<dd class="schemaFieldValue schemaFieldUnknown">?</dd>"""), true)
        assertEquals(drawn.contains("datePeriod"), false)
        assertEquals(drawn.contains("dissolutionDate\":"), false)
        val known = Interpreters.toHtmlString("[[[#!Schema Restaurant\nname\tGone\ndissolutionDate\t2023-05\n]]]")(contextWikiPage)
        assertEquals(known.contains("\"dissolutionDate\":\"2023-05\""), true)
        assertEquals(known.contains("datePeriod"), true)
        // Only a date's: a name that is a question mark is a name.
        assertEquals(InterpreterSchema.isUnknownDate("name", "?"), false)
        assertEquals(InterpreterSchema.isUnknownDate("dateCreated", " ? "), true)
        assertEquals(InterpreterSchema.isUnknownDate("dissolutionDate", "2023?"), false)
      }


      assertEquals(
        InterpreterSchema.toSeqSchemaOrg(
          """#!Schema WebApplication
            |name	AhaWiki
            |url	https://wiki.aha00a.com/w/AhaWiki
            |featureList	https://wiki.aha00a.com/w/AhaWikiFeature
            |applicationCategory	Wiki
            |datePublished	2015-10-21
            |""".stripMargin
        ).toList,
        Seq(
          CalculatedSchemaOrg("UnitTest", "WebApplication", "", "schema:WebApplication"),
          CalculatedSchemaOrg("UnitTest", "WebApplication", "name", "AhaWiki"),
          CalculatedSchemaOrg("UnitTest", "WebApplication", "applicationCategory", "Wiki"),
          CalculatedSchemaOrg("UnitTest", "WebApplication", "datePublished", "2015-10-21"),
          CalculatedSchemaOrg("UnitTest", "WebApplication", "datePublished", "2015-10"),
        )
      )
    }; testInterpreterSchema()

  }
}
