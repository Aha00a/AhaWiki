package logics.wikis

import models.ContextWikiPage
import models.tables.Page
import models.tables.Site

/**
 * Editing part of a page rather than the whole of it.
 *
 * A rendered page carries an edit link per section, and the link has to name the revision it
 * was rendered from along with the line range to open. Both halves of that — which revision,
 * and what the link looks like — were written out twice, once in
 * [[ExtractConvertInjectInterpreter]] for interpreter blocks and once in
 * [[logics.wikis.interpreters.InterpreterWiki]] for headings. The two renderers chunk a page
 * differently, which is why they stay apart; what they cannot disagree about is the link, nor
 * about where what they draw stands ([[TextSource]]).
 */
object PartialEdit {

  /**
   * The revision the reader is looking at.
   *
   * The query string wins, because a reader viewing an old revision should get edit links
   * into that revision rather than into the current one. With no revision in the URL it is
   * the page's latest.
   *
   * Carrying the revision in the link is what lets the save detect that the page moved under
   * the editor while a section was open.
   *
   * It reads the number alone: until 2026-10-07 it read the whole latest revision, content and all.
   * A view asks once (TextSource.OfPage), until 2026-12-27 once for each text drawn in the page.
   */
  def revision(implicit wikiContext: ContextWikiPage): Long = {
    wikiContext.requestWrapper
      .getQueryString("revision")
      .flatMap(v => scala.util.Try(v.toLong).toOption)
      .filter(_ > 0)
      .getOrElse {
        val (database, site) = wikiContext.tupleDatabaseSite
        database.withConnection { implicit connection =>
          implicit val implicitSite: Site = site
          Page.selectLastRevisionNumber(wikiContext.name).getOrElse(0L)
        }
      }
  }

  /** The link that opens these lines for editing. */
  def editUrl(lines: PageLines): String =
    s"/w/${PageNameUrl.encode(lines.page)}?action=edit&revision=${lines.revision}&lineStart=${lines.start}&lineEnd=${lines.end}"

  /**
   * What the link's button says when it is pointed at: `edit`, "Edit section" say, and the lines -- or
   * whose they are, when they are another page's, as a day's are on its month's page.
   */
  def editTitle(edit: String, lines: PageLines)(implicit wikiContext: ContextWikiPage): String =
    s"${if (lines.page == wikiContext.name) edit else s"Edit ${lines.page}"} (r${lines.revision}, ${range(lines.start, lines.end)})"

  /**
   * The lines `start` until `end` as a reader is told them, on the button and then on the edit screen it
   * opens. The screen wrote them itself until 2026-12-27, and said one line more than the button had.
   */
  def range(start: Int, end: Int): String = s"L$start-L${end - 1}"
}
