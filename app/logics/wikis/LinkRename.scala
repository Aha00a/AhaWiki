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
   * to keeps its redirect, as every renamed page did until 2026-12-30. Fifty was the number put to
   * the owner with the plan, and taken.
   */
  val MaxPages: Int = 50

  /**
   * @param text      the text, rewritten or as it was
   * @param rewritten how many links were written to the new name
   * @param left      how many links to the old name the text still has
   */
  final case class Result(text: String, rewritten: Int, left: Int)

  /**
   * The blocks whose lines are wiki text, a line at a time: a link in one is written as a link in
   * the page is. The others either show their text as it is (#!Vim, #!Text), hand it to something
   * that reads it its own way (#!Markdown, #!Map, #!Schema), or have no links.
   */
  private val blocksOfWikiLines = Set("wiki", "table", "fold", "quote", "kanban", "paper", "slide")

  // Stands where a code span or a macro was while a line is read for links. No space, as the key
  // the renderer puts there is none: it ends no address and begins no label.
  private val Filler = '\uE000'

  private val regexMacro: Regex = new ExtractConvertInjectMacro().regex

  def rewrite(text: String, from: String, to: String)(implicit wikiContext: ContextWikiPage): Result = {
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

  /** `text` with what looks like a link to `from` written to `to`, and how many were. */
  private def writtenOver(text: String, from: String, to: String)(implicit wikiContext: ContextWikiPage): (String, Int) =
    RenderLimit.within {
      // Each line with its `\r`, if it has one: what is not a link comes back as it was.
      val lines = text.split("\n", -1)
      val readable = linesOfWikiText(text, lines.length)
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

  /**
   * Which lines of the text are wiki text, counted from 0: not the `#!` lines it begins with, not a
   * block that is none of `blocksOfWikiLines`, and not the lines a block opens and closes on. The
   * blocks are found as the renderer finds them (PageRating.schemaBlocks does the same).
   */
  private def linesOfWikiText(text: String, lineCount: Int)(implicit wikiContext: ContextWikiPage): Array[Boolean] = {
    val pageContent = PageContent(text)
    val whole = pageContent.interpreter.forall(name => blocksOfWikiLines(name.toLowerCase))
    val readable = Array.fill(lineCount)(whole)
    for (index <- 0 until math.min(pageContent.linesBeforeContent, lineCount)) readable(index) = false
    val interpreter = new ExtractConvertInjectInterpreter()
    interpreter.extract(new ExtractConvertInjectBackQuote().extract(text))
    for ((block, lineStart, lineEnd) <- interpreter.blocksWithLines) {
      val ofWikiLines = Interpreters.getInterpreter(block).exists(found => blocksOfWikiLines(found.name.toLowerCase))
      for (line <- lineStart to lineEnd if line >= 1 && line <= lineCount)
        if (!ofWikiLines || line == lineStart || line == lineEnd) readable(line - 1) = false
    }
    readable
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
