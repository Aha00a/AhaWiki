package logics.wikis

import com.aha00a.commons.Implicits._
import logics.AdminLogic
import logics.wikis.interpreters.Interpreters
import models.ContextWikiPage

import java.sql.Connection
import scala.collection.mutable

/**
 * HTML a page's author writes for the page to put out as written: `[[Html(...)]]`, a `#!Html`
 * block, and a `#!Markdown` block, whose library hands on any HTML in it and a link to any address.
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
 *   - PartOf: a piece of a page's text, or several pages' joined, drawn by itself. `refusal` drew
 *     each page whole, and in the whole a piece may be the inside of a `#!Vim` block, which shows
 *     `[[Html(...)]]` as text; by itself the piece would run it. So of a piece's HTML goes out as
 *     written only what a whole page puts out itself. Until 2026-12-26 all of it did, and a page
 *     that was `#!text` ran its text for whoever saw a section of it, by `[[Include(Page#Heading)]]`,
 *     or its day in a month, by `[[InlineDays]]`, or previewed a part of it in the editor.
 *
 * A whole page drawn inside another, by `[[Include(Page)]]`, is drawn AsWritten: its HTML is its
 * own, and went through `refusal` when that page was saved.
 *
 * What the engine writes into markup itself -- a page's name, a value, a label -- goes in through
 * WikiSnippet, which lets nothing of it be read as markup. Nothing here looks at a name.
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

  // A code span inside the construct stands as a placeholder key while the text is drawn
  // (ExtractConvertInject), a new one every time, so the same text would never record the same
  // twice. The key stands for the span's own HTML, which is escaped, so which key it is does not
  // matter: one word for all of them.
  private def recorded(kind: Kind, source: String): (Kind, String) =
    kind -> ExtractConvertInject.regexKey.replaceAllIn(source, "(code)")

  final class Recording extends RawHtml {
    private val buffer = mutable.ArrayBuffer[(Kind, String)]()

    def written: Seq[(Kind, String)] = buffer.toSeq

    override def apply(kind: Kind, source: String, html: => String): String = {
      buffer += recorded(kind, source)
      html
    }
  }

  /**
   * `whole` is what the whole pages put out as written (`written`). It is asked for the first time
   * the piece has any such HTML, which most have not: drawing the pages for it costs as much again.
   */
  final class PartOf(whole: => Seq[(Kind, String)]) extends RawHtml {
    private lazy val ofWhole: Set[(Kind, String)] = whole.toSet

    override def apply(kind: Kind, source: String, html: => String): String =
      if (ofWhole.contains(recorded(kind, source))) html else AsText(kind, source, html)
  }

  /**
   * What `text` puts out as written, in the order it does. A text that is too much to draw is an
   * exception here (RenderLimit.Exceeded): what it had put out until then is not what it puts out.
   */
  def written(text: String)(implicit wikiContext: ContextWikiPage): Seq[(Kind, String)] = RenderLimit.whole {
    val recording = new Recording
    Interpreters.toHtmlString(text)(wikiContext.withRawHtml(recording))
    recording.written
  }

  /**
   * What `after` puts out as written that `before` does not. Each counts as many times as it is
   * written: a block copied is one more block. Where it stands on the page does not count, so
   * moving a block is no change. A page that is too much to draw puts out nothing.
   */
  def added(before: String, after: String)(implicit wikiContext: ContextWikiPage): Seq[(Kind, String)] = {
    val remaining = mutable.Map[(Kind, String), Int]().withDefaultValue(0)
    RenderLimit.within(written(before))(_ => Seq()).foreach(w => remaining(w) += 1)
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
   * reader is not one `mayAdd` lets through -- an owner's save costs nothing more. A text that is
   * too much to draw is refused too: there is no telling what it puts out.
   */
  def refusal(name: String, before: Option[String], after: String)(implicit wikiContext: ContextWikiPage, connection: Connection): Option[String] =
    if (mayAdd(name, before.isDefined)) None
    else try added(before.getOrElse(""), after).headOption.map { case (kind, source) =>
      val line = source.linesIterator.map(_.trim).find(_.nonEmpty).getOrElse("")
      val excerpt = if (line.length > 60) line.take(60) + "..." else line
      s"Not saved: it adds ${kind.label} to the page ($excerpt). [[Html]], #!Html and #!Markdown put HTML on the page as written, " +
        "and only an account this wiki's permissions name, by address or by domain, may add or change them."
    } catch {
      case e: RenderLimit.Exceeded => Some(s"Not saved: the page would be too much to draw - ${e.getMessage}.")
    }
}
