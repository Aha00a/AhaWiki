package logics.wikis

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
   */
  final case class Result(text: String, rewritten: Int, left: Int, values: Int = 0, valuesLeft: Int = 0)

  /**
   * The blocks whose lines are wiki text, a line at a time: a link in one is written as a link in
   * the page is. The others either show their text as it is (#!Vim, #!Text), hand it to something
   * that reads it its own way (#!Markdown, #!Map), or have no links. A #!Schema block has values.
   */
  private val blocksOfWikiLines = Set("wiki", "table", "fold", "quote", "kanban", "paper", "slide")

  // Stands where a code span or a macro was while a line is read for links. No space, as the key
  // the renderer puts there is none: it ends no address and begins no label.
  private val Filler = '\uE000'

  private val regexMacro: Regex = new ExtractConvertInjectMacro().regex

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
    val links = linksRewritten(text, from, to)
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
