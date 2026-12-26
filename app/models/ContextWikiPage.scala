package models

import logics.AhaWikiCache
import logics.ApplicationConf
import logics.wikis.PagePictures
import logics.wikis.RawHtml
import logics.wikis.RenderingMode
import logics.wikis.RenderingMode.RenderingMode
import logics.wikis.TextSource
import models.tables.Site
import play.api.db.Database
import play.api.mvc.Request

import java.time.LocalDate
import scala.collection.mutable

object ContextWikiPage {
  def apply(name: String)(
    implicit
    request: Request[Any],
    database: Database,
    wikiActors: WikiActors,
    applicationConf: ApplicationConf,
    ahaWikiCache: AhaWikiCache,
    site: Site
  ): ContextWikiPage = {
    implicit val provider: RequestWrapper = RequestWrapper()
    new ContextWikiPage(Seq(name), RenderingMode.Normal)
  }

  def preview(name: String)(
    implicit
    request: Request[Any],
    database: Database,
    wikiActors: WikiActors,
    applicationConf: ApplicationConf,
    ahaWikiCache: AhaWikiCache,
    site: Site
  ): ContextWikiPage = {
    implicit val provider: RequestWrapper = RequestWrapper()
    new ContextWikiPage(Seq(name), RenderingMode.Preview)
  }
}

/**
 * The page currently being rendered, and the pages it is being rendered inside of.
 *
 * `seqName` is an include stack, innermost first. A page the reader requested directly has a
 * stack of one; `Include` renders the included page under a [[push]]ed context, so a page
 * reached through two includes has a stack of three.
 *
 * A macro that needs to know it is inside an include asks [[isIncluded]] — `DayHeader` does,
 * to render a day page as a section of a month page rather than as a page of its own.
 */
class ContextWikiPage(
  val seqName: Seq[String],
  val renderingMode: RenderingMode,
  parent: Option[ContextSite] = None,
  /** What this render does with HTML the page's author wrote to go out as written: RawHtml. */
  val rawHtml: RawHtml = RawHtml.AsWritten,
  /**
   * What each code span of the page says, by the key that stands for it until the page is drawn
   * (ExtractConvertInjectBackQuote). A link is asked for its address before that, and in a table or a
   * #!Schema by a drawing of its own, which finds the key there and has never seen the span: so all the
   * drawings of one page share this. An included page has its own, which goes when it is drawn.
   */
  val saidBySpan: mutable.Map[String, String] = mutable.HashMap(),
  /** The pictures in the page's text and their sizes, shared for the same reason. */
  val pictures: PagePictures = new PagePictures(),
  /** Which lines of which page the text drawn under this is, when it is not the page's own (TextSource.current). */
  val textSource: Option[TextSource] = None,
)(
  implicit
  database: Database,
  wikiActors: WikiActors,
  applicationConf: ApplicationConf,
  ahaWikiCache: AhaWikiCache,
  requestWrapper: RequestWrapper,
  site: Site,
  val localDateNow: LocalDate = LocalDate.now(),
) extends ContextSite(parent) {

  /**
   * The page being rendered — inside an include, the included one.
   *
   * This is what nearly every caller wants: attachment keys, edit links, backlinks, schema.org
   * page URLs and self-link detection all belong to the page whose content is on screen, not to
   * whichever page happened to include it.
   *
   * It was `seqName.last` for five years, from the commit that introduced the stack until this
   * one. That was only ever safe because the stack never got past one entry, and the day it did
   * every one of those callers would have quietly addressed the wrong page.
   */
  def name: String = seqName.head

  /** The page the reader asked for — the bottom of the include stack. */
  def nameRoot: String = seqName.last

  /** Whether this page was reached through an include rather than requested directly. */
  def isIncluded: Boolean = seqName.size > 1

  /**
   * The context an included page renders under.
   *
   * Innermost first, so [[name]] follows the include down while [[nameRoot]] stays put. Built
   * through [[ContextSite.contextForPage]] so the included page reuses what this one has already
   * worked out about the site rather than recomputing it per include.
   *
   * It draws the included page's HTML as written, whatever this one does with its own: that HTML
   * is the included page's, which RawHtml.refusal let through when that page was saved.
   */
  def push(name: String): ContextWikiPage = contextForPage(name +: seqName, renderingMode, localDateNow)

  /** The same page as of another date. Specs use it to pin "today". */
  def at(localDateNow: LocalDate): ContextWikiPage = {
    val copy = new ContextWikiPage(seqName, renderingMode, parent, rawHtml, saidBySpan, pictures, textSource)(
      database, wikiActors, applicationConf, ahaWikiCache, requestWrapper, site, localDateNow,
    )
    heldConnection.foreach(copy.holding)
    copy
  }

  /**
   * The same page, drawing its author's HTML as `rawHtml` says. Under this one, so that what it has
   * worked out about the site and the reader is worked out once.
   */
  def withRawHtml(rawHtml: RawHtml): ContextWikiPage = under(rawHtml = rawHtml)

  /** The same page, for a text that is made of the lines `textSource` says. Under this one, as above. */
  def standing(textSource: TextSource): ContextWikiPage =
    if (this.textSource.exists(_ eq textSource)) this else under(textSource = Some(textSource))

  private def under(rawHtml: RawHtml = this.rawHtml, textSource: Option[TextSource] = this.textSource): ContextWikiPage =
    new ContextWikiPage(seqName, renderingMode, Some(this), rawHtml, saidBySpan, pictures, textSource)(
      database, wikiActors, applicationConf, ahaWikiCache, requestWrapper, site, localDateNow,
    )
}
