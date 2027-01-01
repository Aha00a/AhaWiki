package logics.wikis

import logics.wikis.RenderLimit.LimitedPattern
import logics.wikis.interpreters.InterpreterMap
import logics.wikis.interpreters.InterpreterWiki
import logics.wikis.interpreters.Interpreters
import logics.wikis.interpreters.ahaMark.AhaMarkLink
import models.ContextWikiPage
import models.PageContent
import models.tables.CalculatedLink

import scala.util.matching.Regex

/**
 * A page's text with its links to one page written to another: what a rename does to the pages that
 * link to the page it moves, when it is asked to (PageLogic.rename).
 *
 * Until 2026-12-30 a rename left every link as it was and a redirect under the old name to carry
 * them. On the owner's wiki the links were then written to the new name by hand, page by page, and
 * the redirect deleted: a place's page moved to `Name(branch)` is linked from the pages of the days
 * it was gone to.
 *
 * Which stretches of a text are links is the renderer's to say, and it says it by taking the text
 * apart: code spans, blocks and macros out first, and what is left read line by line. This does not
 * do that again. It writes over what looks like a link on the lines where one can be, and then asks
 * the renderer for the links of the text before and after (`Interpreters.toSeqLink`, which is what
 * a page's links are stored from). The new text is kept only if every stretch written over was a
 * link to the old name and is one to the new, and no other link came or went. Otherwise the text is
 * given back as it was, with how many links to the old name it has. So what this reads wrongly
 * costs a link that is not rewritten, and never a text that says something else.
 */
object LinkRename {
  /**
   * How many pages one rename rewrites the links of. Each is read twice for its links and saved,
   * in the request that renames, and each is a line in the list of changes: a page that more link
   * to keeps its redirect, as every renamed page did until 2026-12-30.
   *
   * Fifty for its first day, a guess. The owner, 2026-12-31: too few -- a restaurant of their wiki had
   * 93 day pages linking to it. Five hundred is from what the rename form took in production that
   * day, which reads every such page as the rename does: 1 to 3ms a page over a form with none
   * (28 pages 33ms, 38 pages 46ms, 46 pages 134ms; medians of twelve). So some 1.5s for the form
   * of a page 500 link to, and that and the saves for its rename.
   */
  val MaxPages: Int = 500

  /**
   * @param text       the text, rewritten or as it was
   * @param rewritten  how many links were written to the new name
   * @param left       how many links to the old name the text still has
   * @param values     how many values of its `#!Schema` blocks were written to the new name
   * @param valuesLeft how many values of them still are the old name
   * @param rows       how many rows of its `#!Map` blocks were written to the new name
   */
  final case class Result(text: String, rewritten: Int, left: Int, values: Int = 0, valuesLeft: Int = 0, rows: Int = 0)

  /**
   * The blocks whose lines are wiki text, a line at a time: a link in one is written as a link in
   * the page is. The others either show their text as it is (#!Vim, #!Text), hand it to something
   * that reads it its own way (#!Markdown), or have no links. A #!Schema block has values, and a
   * #!Map rows with a name each (`mapRowsRewritten`).
   */
  private val blocksOfWikiLines = Set("wiki", "table", "fold", "quote", "kanban", "paper", "slide")

  // Stands where a code span or a macro was while a line is read for links. No space, as the key
  // the renderer puts there is none: it ends no address and begins no label.
  private val Filler = '\uE000'

  private val regexMacro: Regex = new ExtractConvertInjectMacro().regex

  // A map's `home=place`, a word of its own on a block's first line (InterpreterMap.parseShebang).
  private val regexHome: Regex = """(?i)((?<=\s)home=)(\S+)""".limited

  /**
   * `text` with its links to `from` written to `to`, and with `values` the values of its `#!Schema`
   * blocks that are `from` too.
   *
   * A value that is a page's name is drawn as a link to that page, so it follows the page as a link
   * does: left as it was, it would lead where nothing is. For a day of 2026-12-30 values were left,
   * for fear that one names another thing of the same name. It would have gone to this page all the
   * same, before the rename, and the owner pointed out that the pages that hold one are as easily
   * found as those that link. The page that moves keeps its own values (`values = false`): they say
   * what the thing is called, which a new name of its page does not change.
   */
  def rewrite(text: String, from: String, to: String, values: Boolean = true)(implicit wikiContext: ContextWikiPage): Result = {
    val links = mapRowsRewritten(linksRewritten(text, from, to), from, to)
    if (!values) links
    else {
      val before = valuesOf(links.text)
      val naming = before.count(_.value == from)
      if (naming == 0 || from == to || !WikiSnippet.holdsNoMarkup(to)) links.copy(valuesLeft = naming)
      else {
        val (written, count) = valuesWrittenOver(links.text, from, to)
        // Every value that was the old name is the new one, nothing else of the blocks is otherwise,
        // and no link came or went.
        val asMeant = count > 0 &&
          valuesOf(written) == before.map(row => if (row.value == from) row.copy(value = to) else row) &&
          linksOf(written) == linksOf(links.text)
        if (asMeant) links.copy(text = written, values = count) else links.copy(valuesLeft = naming)
      }
    }
  }

  private def linksRewritten(text: String, from: String, to: String)(implicit wikiContext: ContextWikiPage): Result = {
    val before = linksOf(text)
    val toFrom = before.count(_.dst == from)
    // A name with a mark of markup in it is put into no text: `x[[Html(...)` before a `]]` that
    // happens to follow the link would be a macro, and the links alone would not show it.
    if (toFrom == 0 || from == to || !WikiSnippet.holdsNoMarkup(to)) Result(text, 0, toFrom)
    else {
      val (written, count) = writtenOver(text, from, to)
      lazy val after = linksOf(written)
      def others(links: Seq[CalculatedLink]): Seq[CalculatedLink] = links.filterNot(link => link.dst == from || link.dst == to)
      val asMeant = count > 0 &&
        toFrom - after.count(_.dst == from) == count &&
        after.count(_.dst == to) - before.count(_.dst == to) == count &&
        others(after) == others(before)
      if (asMeant) Result(written, count, toFrom - count) else Result(text, 0, toFrom)
    }
  }

  /**
   * `links` with the rows of its text's `#!Map` blocks that are named `from` named `to`.
   *
   * A row whose name is a page's is drawn as that page's, and stored as a link to it: under
   * `pages=` the page is drawn in the row's place, and a row with a name and nothing else says that
   * the page is of a place yet to visit. Until 2027-01-02 a rename left the rows: the page lost its
   * row, and the row kept a redirect under the old name, with nothing said. The day before, that is
   * what one did on the owner's wiki.
   *
   * The name is the whole cell under `Name`, as a value is the whole cell of a `#!Schema` block. A
   * row of another thing of the same name goes along: it was drawn as this page before the rename
   * too, and the form that asks shows its page among those to be written. A map that is a copy of a
   * sheet is left as it is, with its link: the sheet would write the old name back.
   *
   * A map's `home=` names the place it opens round, by the name of one of its rows with the spaces
   * taken out (InterpreterMap.withHome). When that row is renamed it is written with it: left as it
   * was it would name no place, and the map would open somewhere else with nothing said. It was left
   * on the first day of this, 2027-01-02.
   *
   * Kept only if the maps then read as they did with those names changed and nothing else, and no
   * other link or value came or went. A table is read as CSV, and this writes it a line at a time.
   */
  private def mapRowsRewritten(links: Result, from: String, to: String)(implicit wikiContext: ContextWikiPage): Result =
    if (from == to || !WikiSnippet.holdsNoMarkup(to)) links
    else {
      val before = mapTables(links.text)
      def named(table: MapTable): MapTable = {
        val at = table.head.indexOf("Name")
        val rows = table.rows.map(row => if (at >= 0 && row.lift(at).contains(from)) row.updated(at, to) else row)
        table.copy(home = if (rows != table.rows && table.home == asHome(from)) asHome(to) else table.home, rows = rows)
      }
      if (before.map(named) == before) links
      else {
        val (written, count) = mapRowsWrittenOver(links.text, from, to)
        lazy val linksAfter = linksOf(written)
        def others(all: Seq[CalculatedLink]): Seq[CalculatedLink] = all.filterNot(link => link.dst == from || link.dst == to)
        val asMeant = count > 0 &&
          mapTables(written) == before.map(named) &&
          others(linksAfter) == others(linksOf(links.text)) &&
          valuesOf(written) == valuesOf(links.text)
        // What is left is counted anew: a row of a page is one of the links the text had to it.
        if (asMeant) links.copy(text = written, rows = count, left = linksAfter.count(_.dst == from)) else links
      }
    }

  /** The `#!Map` blocks of the text that hold their own table, each with the lines it opens and closes on, counted from 1. */
  private def mapBlocks(text: String)(implicit wikiContext: ContextWikiPage): Seq[(String, Int, Int)] = {
    val interpreter = new ExtractConvertInjectInterpreter()
    interpreter.extract(new ExtractConvertInjectBackQuote().extract(text))
    interpreter.blocksWithLines.filter { case (block, _, _) =>
      Interpreters.getInterpreter(block).exists(_.name.equalsIgnoreCase("map")) &&
        InterpreterMap.parseShebang(PageContent(block).argument).url.isEmpty
    }
  }

  /** What a map reads of its block, as far as a rename may change it: the place it opens round, the names of its columns, its rows. */
  private final case class MapTable(home: String, head: Seq[String], rows: Seq[Seq[String]])

  /** A place's name as `home=` has it: a word of a block's first line, so without its spaces. */
  private def asHome(name: String): String = name.filterNot(_.isWhitespace)

  /** The tables of those blocks, as a map reads them. */
  private def mapTables(text: String)(implicit wikiContext: ContextWikiPage): Seq[MapTable] =
    mapBlocks(text).map { case (block, _, _) =>
      val content = PageContent(block)
      val (head, rows) = InterpreterMap.table(content)
      MapTable(InterpreterMap.parseShebang(content.argument).home, head, rows)
    }

  /**
   * `text` with the cells under `Name` that are `from` written as `to`, in the rows of those blocks,
   * and how many were. A block's first line under its `#!` lines names its columns, with tabs between.
   * The `home=` of a block one of whose rows was written is written too, when it named that row.
   */
  private def mapRowsWrittenOver(text: String, from: String, to: String)(implicit wikiContext: ContextWikiPage): (String, Int) =
    RenderLimit.within {
      val lines = text.split("\n", -1)
      var count = 0
      for ((_, lineStart, lineEnd) <- mapBlocks(text)) {
        // Between the lines the block opens and closes on; those are counted from 1, these from 0.
        val inside = (lineStart until lineEnd - 1).filter(index => index < lines.length && !lines(index).startsWith("#!"))
        val at = inside.headOption.fold(-1)(header => lines(header).stripSuffix("\r").split("\t", -1).indexOf("Name"))
        val before = count
        if (at >= 0) for (index <- inside.tail) {
          val line = lines(index)
          val (words, end) = if (line.endsWith("\r")) (line.dropRight(1), "\r") else (line, "")
          val cells = words.split("\t", -1)
          if (cells.lift(at).contains(from)) {
            count += 1
            lines(index) = cells.updated(at, to).mkString("\t") + end
          }
        }
        // The word `home=` of the line the block opens on, and of the `#!` lines under it.
        if (count > before) for (index <- (lineStart - 1 until lineEnd - 1).filter(index => index >= 0 && index < lines.length && !inside.contains(index)))
          lines(index) = regexHome.replaceAllIn(lines(index), m =>
            Regex.quoteReplacement(if (m.group(2) == asHome(from)) m.group(1) + asHome(to) else m.matched))
      }
      (lines.mkString("\n"), count)
    }(_ => (text, 0))

  /** The links a page's text is stored with, as PageLogic.calculate reads them. */
  private def linksOf(text: String)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] =
    Interpreters.toSeqLink(PageContent(text)).filterNot(_.isDstExternal)

  /** The values a page's text is stored with, as PageLogic.calculate reads them. */
  private def valuesOf(text: String)(implicit wikiContext: ContextWikiPage): Seq[models.tables.CalculatedSchemaOrg] =
    Interpreters.toSeqSchemaOrg(PageContent(text))

  /**
   * `text` with the cells of its `#!Schema` blocks that are `from` written as `to`, and how many were.
   * A line of such a block is a property and its values, with tabs between; a line that begins with
   * `#` is a comment.
   */
  private def valuesWrittenOver(text: String, from: String, to: String)(implicit wikiContext: ContextWikiPage): (String, Int) =
    RenderLimit.within {
      val lines = text.split("\n", -1)
      val kinds = kindsOfLines(text, lines.length)
      var count = 0
      val written = lines.zipWithIndex.map { case (line, index) =>
        if (kinds(index) != OfValues || line.startsWith("#")) line
        else {
          val (words, lineEnd) = if (line.endsWith("\r")) (line.dropRight(1), "\r") else (line, "")
          val cells = words.split("\t", -1)
          // The first is the property. A value is the whole cell: a name inside a longer one is another name.
          val rewritten = cells.zipWithIndex.map { case (cell, at) => if (at > 0 && cell == from) { count += 1; to } else cell }
          rewritten.mkString("\t") + lineEnd
        }
      }
      (written.mkString("\n"), count)
    }(_ => (text, 0))

  /** `text` with what looks like a link to `from` written to `to`, and how many were. */
  private def writtenOver(text: String, from: String, to: String)(implicit wikiContext: ContextWikiPage): (String, Int) =
    RenderLimit.within {
      // Each line with its `\r`, if it has one: what is not a link comes back as it was.
      val lines = text.split("\n", -1)
      val readable = kindsOfLines(text, lines.length).map(_ == OfWikiText)
      // The line that sends the page on, if it is one that does: the first of the `#!` lines it begins with.
      val redirect = lines.indices.take(PageContent(text).linesBeforeContent).find(index => lines(index).startsWith("#!redirect"))
      var count = 0
      val written = lines.zipWithIndex.map { case (line, index) =>
        val (rewritten, n) =
          if (redirect.contains(index)) redirectWritten(line, from, to)
          else if (readable(index)) lineWritten(line, from, to)
          else (line, 0)
        count += n
        rewritten
      }
      (written.mkString("\n"), count)
    }(_ => (text, 0))

  // What a line of a text is read as here: wiki text, a line of a `#!Schema` block, or neither.
  private val OfWikiText = 'w'
  private val OfValues = 's'
  private val OfNeither = '-'

  private def kindOf(interpreter: String): Char = interpreter.toLowerCase match {
    case name if blocksOfWikiLines(name) => OfWikiText
    case "schema" => OfValues
    case _ => OfNeither
  }

  /**
   * What each line of the text is, counted from 0. Wiki text is not the `#!` lines the text begins
   * with, not a block that is none of `blocksOfWikiLines`, and not the lines a block opens and closes
   * on; the lines between those of a `#!Schema` block are its values. The blocks are found as the
   * renderer finds them (PageRating.schemaBlocks does the same).
   */
  private def kindsOfLines(text: String, lineCount: Int)(implicit wikiContext: ContextWikiPage): Array[Char] = {
    val pageContent = PageContent(text)
    val kinds = Array.fill(lineCount)(pageContent.interpreter.fold(OfWikiText)(kindOf))
    for (index <- 0 until math.min(pageContent.linesBeforeContent, lineCount)) kinds(index) = OfNeither
    val interpreter = new ExtractConvertInjectInterpreter()
    interpreter.extract(new ExtractConvertInjectBackQuote().extract(text))
    for ((block, lineStart, lineEnd) <- interpreter.blocksWithLines) {
      val kind = Interpreters.getInterpreter(block).fold(OfNeither)(found => kindOf(found.name))
      for (line <- lineStart to lineEnd if line >= 1 && line <= lineCount)
        kinds(line - 1) = if (line == lineStart || line == lineEnd) OfNeither else kind
    }
    kinds
  }

  /** A page's `#!redirect` line, sent on to `to` when it goes to `from`. */
  private def redirectWritten(line: String, from: String, to: String): (String, Int) = {
    val (words, lineEnd) = if (line.endsWith("\r")) (line.dropRight(1), "\r") else (line, "")
    val target = words.substring("#!redirect".length).trim
    pageAndSuffix(target) match {
      case Some((prefix, page, suffix)) if page == from && goesTo(prefix + to + suffix, to, suffix) =>
        (s"#!redirect $prefix$to$suffix$lineEnd", 1)
      case _ => (line, 0)
    }
  }

  private def lineWritten(line: String, from: String, to: String)(implicit wikiContext: ContextWikiPage): (String, Int) =
    if (line.indexOf('[') < 0) (line, 0)
    else {
      val matches = InterpreterWiki.regexLink.findAllMatchIn(masked(line)).filter(_.group(1) == null).toSeq
      // From the last to the first, so that the places of those before one stay what they were.
      matches.foldRight((line, 0)) { case (m, (soFar, count)) =>
        linkWritten(line, m, from, to) match {
          case Some(link) => (soFar.substring(0, m.start) + link + soFar.substring(m.end), count + 1)
          case None => (soFar, count)
        }
      }
    }

  /** `line` with a filler in the place of every letter of its code spans and macros, which hold no link. */
  private def masked(line: String): String = {
    def fill(m: Regex.Match): String = Regex.quoteReplacement(Filler.toString * m.matched.length)
    regexMacro.replaceAllIn(ExtractConvertInjectBackQuote.regexSpan.replaceAllIn(line, fill _), fill _)
  }

  // The three ways a link is written, with words after its target or with none. What is written with
  // them is a link an author wrote, to a name `rewrite` has found no mark of markup in.
  private def plain(target: String, words: String): String = if (words.isEmpty) s"[$target]" else s"[$target $words]"
  private def barred(target: String, words: String): String = if (words.isEmpty) plain(target, words) else s"[$target|$words]"
  private def quoted(target: String, words: String): String = if (words.isEmpty) s"""["$target"]""" else s"""["$target" $words]"""

  // The groups of InterpreterWiki.regexLink that hold a link's target, each with the group of its
  // words and how such a link is written. A bare address (group 2) is no link to a page.
  private val forms: Seq[(Int, Option[Int], (String, String) => String)] = Seq(
    (3, None, quoted),
    (4, Some(5), barred),
    (6, None, plain),
    (7, Some(8), quoted),
    (9, Some(10), plain),
    (11, None, plain),
  )

  /** The link `m` found in `line`, written to `to`: None when it is no link to `from`, or no form can hold the new one. */
  private def linkWritten(line: String, m: Regex.Match, from: String, to: String)(implicit wikiContext: ContextWikiPage): Option[String] =
    forms.collectFirst { case (targetGroup, wordsGroup, asWritten) if m.group(targetGroup) != null =>
      // Read off the line itself: the match is of the line with its code spans filled in.
      val target = line.substring(m.start(targetGroup), m.end(targetGroup))
      val words = wordsGroup.map(group => line.substring(m.start(group), m.end(group))).getOrElse("")
      pageAndSuffix(target).filter(_._2 == from).flatMap { case (prefix, _, suffix) =>
        val newTarget = prefix + to + suffix
        // As it was written first, then the forms that hold more: a name with a space in it and words
        // after it needs the bar, and one the bar cannot hold, the quotes.
        val candidates = Seq(asWritten, plain _, barred _, quoted _).map(_(newTarget, words))
        candidates.distinct.find(candidate => reads(candidate, newTarget, words) && goesTo(newTarget, to, suffix))
      }
    }.flatten

  /** A link's target as (`wiki:` or nothing, the page, what follows its name). None for an address or a place on the page itself. */
  private def pageAndSuffix(target: String): Option[(String, String, String)] = {
    val prefix = if (target.startsWith("wiki:")) "wiki:" else ""
    val named = target.stripPrefix("wiki:")
    val (page, suffix) = AhaMarkLink.splitSuffix(named)
    if (PageNameLogic.isExternal(named) || page.isEmpty) None else Some((prefix, page, suffix))
  }

  /** Whether `target` is read as the page `page` and `suffix` after it: a `#` in a new name would begin an anchor. */
  private def goesTo(target: String, page: String, suffix: String): Boolean =
    pageAndSuffix(target).exists { case (_, readPage, readSuffix) => readPage == page && readSuffix == suffix }

  /** Whether `candidate`, standing alone, is read as one link to `target` that says `words`. */
  private def reads(candidate: String, target: String, words: String): Boolean =
    InterpreterWiki.regexLink.findFirstMatchIn(candidate)
      .filter(m => m.start == 0 && m.end == candidate.length && m.group(1) == null && m.group(2) == null)
      .flatMap(InterpreterWiki.uriAndAlias)
      .contains((target, words))
}
