package logics.wikis

import logics.wikis.interpreters.InterpreterWiki
import models.ContextWikiPage
import models.PageContent

/**
 * One section of a page's markup: a heading and everything under it, down to the next heading of
 * the same or a higher level.
 *
 * `[[Include(Page#Heading)]]` uses it. A section runs by level, not by the next heading of any
 * kind, so asking for `== Usage` brings its `=== Examples` along and stops at the next `== ` — the
 * same range the partial editor takes for the heading, and for the same reason: a section is what
 * the author would select with the mouse to move it.
 *
 * The range is the renderer's own (InterpreterWiki.sections). A line that begins `== ` inside a block
 * is text the author wrote — a transcript, a diff, a wiki-syntax example — not a heading, so it neither
 * ends a section early nor is taken for the one that was asked for. Until 2026-12-27 the ranges were
 * read here too, in a way of its own that took a `[[[` quoted in a code span for the beginning of a block.
 *
 * @param markup      the section as it is written, its heading's line included
 * @param linesBefore how many of the page's content lines come before it
 */
final case class PageSection(markup: String, linesBefore: Int)

object PageSection {
  /**
   * The section under the first heading whose title is `title`, or None.
   *
   * The title is compared as written, trimmed. A heading that carries markup — `== [Dev]Deploying`
   * — is asked for with the markup, because that is what is on the page to copy; stripping it would
   * need a second opinion on what the renderer shows, and the two would drift.
   */
  def extract(markup: String, title: String)(implicit wikiContext: ContextWikiPage): Option[PageSection] = {
    val pageContent = PageContent(markup)
    val lines = pageContent.content.split("""\r\n|\n""", -1)
    def isAskedFor(headingLine: String): Boolean = headingLine match {
      case InterpreterWiki.regexHeading(_, _, written, _, _) => written.trim == title.trim
      case _ => false
    }
    InterpreterWiki.sections(pageContent).find(section => isAskedFor(lines(section.start - 1))).map { section =>
      PageSection(lines.slice(section.start - 1, section.end - 1).mkString("\n"), section.start - 1)
    }
  }
}
