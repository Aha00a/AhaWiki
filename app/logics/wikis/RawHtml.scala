package logics.wikis

import com.aha00a.commons.Implicits._
import logics.AdminLogic
import logics.wikis.interpreters.Interpreters
import models.ContextWikiPage

import java.sql.Connection
import scala.collection.mutable

/**
 * HTML a page's author writes for the page to put out as written: `[[Html(...)]]`, a `#!Html`
 * block, and a `#!Markdown` block, whose txtmark hands on any HTML in it and a link to any address.
 * They are how a page carries a script, a frame or a form, and the owner's pages use them for that
 * (2026-12-01: 49 pages on one site, 10 on another, every one of them written by the owner alone).
 *
 * On a site whose permissions let anyone with an account write pages, they let anyone with an
 * account run a script in every reader's browser. Three ways to stop that were weighed:
 *
 *   - Clean the HTML for everyone. The owner's scripts and frames are the point of those pages;
 *     cleaning them out breaks the pages, and is not what anyone asked for.
 *   - Decide when a page is drawn, by who saved it last. A stranger's typo fix would switch the
 *     owner's HTML off, and a stranger's HTML would lie in the text, drawn as text, until the next
 *     time the owner saved the page -- and then run, under the owner's name.
 *   - Decide when a page is saved. This one: `refusal` below. HTML already on a page stays as it is,
 *     anyone who may write the page may still edit around it, move it or take it out, and only an
 *     account the site's permissions name may put HTML there that was not there before.
 *
 * "Named" is `mayAdd`: a site admin, or someone whom the rows that name an address or a domain
 * (PermissionLogic.byName) let write the page. A row for everyone or for anyone logged in names
 * nobody, and is the very row that let a stranger in.
 *
 * What a text puts out is learnt by drawing it, not by reading it for the three spellings: a
 * variable can assemble `[[Html(` out of pieces (`{{a}}{{b}}`), `#!WikiSyntaxPreview Html` draws a
 * block through #!Html without saying `#!Html`, and #!Paper, #!Slide, #!Quote, #!Fold and #!Table
 * draw what is inside them. So the three constructs report what they put out to `ContextWikiPage.rawHtml`,
 * which a render sets to one of:
 *
 *   - AsWritten: a page's own text, which went through `refusal` when it was saved. The default.
 *   - AsText: text nobody vouches for -- what `/api/renderAhaMark` draws for a Kanban card, sent
 *     by the browser of whoever is looking at the board. Shown as written, as text.
 *   - Recording: what `refusal` draws a text with, to list what it puts out.
 *
 * A page drawn inside another, by `[[Include]]` or `[[InlineDays]]`, is drawn AsWritten: its HTML
 * is its own, and went through `refusal` when that page was saved.
 */
sealed trait RawHtml {
  /** `html`, the HTML the construct puts out for `source`, the text its author wrote, as this render puts it. */
  def apply(kind: RawHtml.Kind, source: String, html: => String): String
}

object RawHtml {
  sealed abstract class Kind(val label: String, val isBlock: Boolean)

  object Kind {
    case object HtmlMacro extends Kind("[[Html]]", isBlock = false)
    case object HtmlBlock extends Kind("#!Html", isBlock = true)
    case object Markdown extends Kind("#!Markdown", isBlock = true)
  }

  case object AsWritten extends RawHtml {
    override def apply(kind: Kind, source: String, html: => String): String = html
  }

  case object AsText extends RawHtml {
    override def apply(kind: Kind, source: String, html: => String): String =
      if (kind.isBlock) s"<pre>${source.escapeHtml()}</pre>" else source.escapeHtml()
  }

  final class Recording extends RawHtml {
    private val buffer = mutable.ArrayBuffer[(Kind, String)]()

    def written: Seq[(Kind, String)] = buffer.toSeq

    // A code span inside the construct stands as a placeholder key while the text is drawn
    // (ExtractConvertInject), a new one every time, so the same text would never record the same
    // twice. The key stands for the span's own HTML, which is escaped, so which key it is does not
    // matter: one word for all of them.
    override def apply(kind: Kind, source: String, html: => String): String = {
      buffer += kind -> ExtractConvertInject.regexKey.replaceAllIn(source, "(code)")
      html
    }
  }

  /** What `text` puts out as written, in the order it does. */
  def written(text: String)(implicit wikiContext: ContextWikiPage): Seq[(Kind, String)] = {
    val recording = new Recording
    Interpreters.toHtmlString(text)(wikiContext.withRawHtml(recording))
    recording.written
  }

  /**
   * What `after` puts out as written that `before` does not. Each counts as many times as it is
   * written: a block copied is one more block. Where it stands on the page does not count, so
   * moving a block is no change.
   */
  def added(before: String, after: String)(implicit wikiContext: ContextWikiPage): Seq[(Kind, String)] = {
    val remaining = mutable.Map[(Kind, String), Int]().withDefaultValue(0)
    written(before).foreach(w => remaining(w) += 1)
    written(after).filter { w =>
      if (remaining(w) > 0) {
        remaining(w) -= 1
        false
      } else true
    }
  }

  /**
   * Whether the reader may put new HTML on `name`: a site admin (the instance's admin is one on
   * every site), or someone the rows that name an address or a domain let write the page. Not
   * someone who is not logged in, whatever the rows say.
   */
  def mayAdd(name: String, pageExists: Boolean)(implicit wikiContext: ContextWikiPage, connection: Connection): Boolean =
    wikiContext.requestWrapper.getUser.exists { user =>
      AdminLogic.isSiteAdminBySeq(wikiContext.site.seq, user.seq)(wikiContext.databaseHeldFirst) ||
        wikiContext.wikiPermission.byName.isWritable(name, pageExists)
    }

  /**
   * None when the reader may save `after` over `before` (None for a page not yet written); the
   * reason, when not. Asked by every save after its own permission check, and only drawn when the
   * reader is not one `mayAdd` lets through -- an owner's save costs nothing more.
   */
  def refusal(name: String, before: Option[String], after: String)(implicit wikiContext: ContextWikiPage, connection: Connection): Option[String] =
    if (mayAdd(name, before.isDefined)) None
    else added(before.getOrElse(""), after).headOption.map { case (kind, source) =>
      val line = source.linesIterator.map(_.trim).find(_.nonEmpty).getOrElse("")
      val excerpt = if (line.length > 60) line.take(60) + "..." else line
      s"Not saved: it adds ${kind.label} to the page ($excerpt). [[Html]], #!Html and #!Markdown put HTML on the page as written, " +
        "and only an account this wiki's permissions name, by address or by domain, may add or change them."
    }
}
