package logics.wikis

import models.ContextWikiPage

/**
 * Lines of a page: from `start` until `end`, counted from 1 among its content lines, its `#!` lines left
 * out, as every edit link counts (Wiki.partialEdit).
 */
final case class PageLines(page: String, revision: Long, start: Int, end: Int)

/**
 * Which lines of which page a text that is being drawn is made of: what an Edit button in it opens.
 *
 * Not every text is drawn with the page it is on. What stands in a block -- a quote, a fold, an example --
 * is drawn by itself and counts its lines from its own first one; so does a section that is included.
 * A month's page is made of its days', and what a macro makes, or a comment on a card, is on no page at
 * all. Until 2026-12-27 a heading in any of them, a month's days aside, linked to the lines of that
 * number of the page, whatever stood there.
 *
 * The context a text is drawn under says which it is (ContextWikiPage.standing).
 */
trait TextSource {
  /** The lines `start` until `end` of the text, as lines of the page they are on. None when they are on none. */
  def lines(start: Int, end: Int): Option[PageLines]

  /** Of a text that begins after the first `before` lines of this one. */
  final def after(before: Int): TextSource = (start, end) => lines(before + start, before + end)
}

object TextSource {
  /** Of a text on no line of a page: nothing in it can be opened for editing. */
  val Nowhere: TextSource = (_, _) => None

  /** Of a page's content, whole. The revision is a query, so it is asked for with the first line, and once. */
  final class OfPage(page: String, revisionDrawn: => Long) extends TextSource {
    private lazy val revision = revisionDrawn
    override def lines(start: Int, end: Int): Option[PageLines] = Some(PageLines(page, revision, start, end))
  }

  /** Of the text drawn under this context: what the context says, or the content of its page. */
  def current(implicit wikiContext: ContextWikiPage): TextSource =
    wikiContext.textSource.getOrElse(new OfPage(wikiContext.name, PartialEdit.revision))
}
