package logics.wikis.interpreters

import com.aha00a.commons.Implicits._
import logics.wikis.RenderLimit
import logics.wikis.TextSource
import logics.wikis.macros.MacroError
import models.{PageContent, ContextWikiPage}
import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, TextNode}
import play.api.Logging

import scala.jdk.CollectionConverters._
import scala.util.control.NonFatal

object Interpreters extends TraitInterpreterOfPageContent with Logging {

  import models.tables.CalculatedLink
  import models.tables.CalculatedSchemaOrg

  val map: Map[String, TraitInterpreter] = Seq(
    InterpreterWiki,
    InterpreterPaper,
    InterpreterSlide,

    InterpreterWikiSyntaxPreview,

    InterpreterComment,
    InterpreterHtml,
    InterpreterText,
    InterpreterMarkdown,
    InterpreterQuote,
    InterpreterFold,

    InterpreterVim,
    InterpreterTable,
    InterpreterGraph,
    InterpreterMath,
    InterpreterMap,
    InterpreterMermaid,
    InterpreterKanban,
    InterpreterGantt,

    InterpreterSchema,
    InterpreterQuery,
  ).map(m => m.name.toLowerCase -> m).toMap + ("AhaTracQuote".toLowerCase -> InterpreterQuote)

  def getInterpreter(pageContent: PageContent): Option[TraitInterpreter] = {
    map.get(pageContent.interpreter.map(_.toLowerCase).getOrElse("wiki"))
  }

  def getInterpreter(content: String): Option[TraitInterpreter] = {
    map.get(interpreterName(content).getOrElse("wiki").toLowerCase)
  }

  // The first word after the `#!` lines that say something of the page -- who may read it, a variable --
  // or none, when there are only such lines.
  private[wikis] def interpreterName(content: String): Option[String] = {
    if (content == null) {
      None
    } else {
      val normalized = if (content.startsWith("\n#!")) content.substring(1) else content
      normalized
        .linesIterator
        .takeWhile(_.startsWith("#!"))
        .map(_.substring(2))
        .filterNot(_.startsWith("read"))
        .filterNot(_.startsWith("write"))
        .filterNot(_.startsWith("redirect"))
        .filterNot(d => d == "var" || d.startsWith("var ") || d.startsWith("var\t"))
        .flatMap(_.split("""\s+"""))
        .find(_.nonEmpty)
    }
  }

  /**
   * `f`, a drawing or a reading of the page's text, under RenderLimit. When the text is too much, a
   * line in the log and `instead` of the reason. A line too when it was not, but came near.
   */
  def limited[A](f: => A)(instead: String => A)(implicit wikiContext: ContextWikiPage): A = RenderLimit.within {
    val made = f
    RenderLimit.nearly.foreach(used => logger.info(s"Much to draw on page '${wikiContext.name}': $used"))
    made
  } { reason =>
    logger.warn(s"Too much to draw on page '${wikiContext.name}': $reason")
    instead(reason)
  }

  /** What stands where a text that is too much to draw would have been. */
  def notDrawn(reason: String)(implicit wikiContext: ContextWikiPage): String = MacroError.toHtmlString(s"Not drawn - $reason.")

  // Under a context that says where the text stands, so that all that is drawn in the page asks for its revision once.
  override def toHtmlString(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): String = limited(wikiContext.pictures.whileDrawing(pageContent.raw)(
    getInterpreter(pageContent)
      .map(render(_, pageContent)(wikiContext.standing(TextSource.current)))
      .getOrElse(MacroError.html(s"Interpreter not found.<br/><pre>${s"[[[${pageContent.raw}]]]".escapeHtml()}</pre>"))
  ))(notDrawn)

  /**
   * A page's text, all of it: the words that say which pages are like it (PageLogic.calculate).
   *
   * It is read off the drawing of the whole page, here and not in each interpreter. #!Kanban and
   * #!gantt had a `toText` of their own until 2026-12-27, and nothing ever asked them for it.
   */
  def toText(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): String = limited(textTree(pageContent).text())(_ => "")

  def toText(content: String)(implicit wikiContext: ContextWikiPage): String = toText(PageContent(content))

  /**
   * What a page says, for the few words about it that stand under its name: in the card of a shared
   * link, in a search result, in the preview of a link. So it is the page's text without its name,
   * and without what is there to be pressed or to find one's way by. Until 2026-12-27 a page with a
   * graph said «≤ 32 all 1.0x 1.0x 80 -120 ON», one with a map its buttons, and a day's page twelve
   * dates before its first word.
   *
   * What a block draws of that kind says so itself, by `data-nosnippet`, the mark a search engine
   * reads for the same thing. The words for similar pages keep all of it: it is by the dates around
   * it that a day's page is like its neighbours.
   */
  def toSnippet(content: String)(implicit wikiContext: ContextWikiPage): String = limited(snippet(textTree(PageContent(content))))(_ => "")

  /** The same of a page, or a part of one, that is drawn already; what is not said of it goes. */
  def snippet(tree: Document)(implicit wikiContext: ContextWikiPage): String = {
    // Nor what is not shown until it is asked for, as a map's table, which is its list over again.
    tree.select("[data-nosnippet], [hidden]").remove()
    // A board is its source until its script draws it: marks, ids, and who did what to which card.
    tree.select("div.InterpreterKanban > pre").asScala.foreach(source => source.replaceWith(new TextNode(InterpreterKanban.titles(source.wholeText))))
    // The page's name, as `= Access Control` is of AccessControl.
    def letters(name: String): String = name.replaceAll("""\s""", "").toLowerCase
    Option(tree.selectFirst("h1")).filter(title => letters(title.text) == letters(wikiContext.name)).foreach(_.remove())
    tree.text()
  }

  /** The page as drawn, less what is drawn on it that is not text and with what is text but not drawn as such. */
  private def textTree(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): Document = {
    val html = toHtmlString(pageContent)
    RenderLimit.spendOnTree(html)
    val document = Jsoup.parse(html)
    document.select(".headingNumber").remove()
    // The contents list a page of seven or more headings gets. It is the headings again, so the
    // text -- a page's description, its link preview, its terms for similar pages -- began with
    // every heading title in a row until 2026-11-21. Matched by its toggle button, because an
    // author's own `#!var class toc` wraps the whole page in a plain `div.toc`.
    document.select("div.toc:has(> button.tocToggle)").remove()
    // What a Copyable shows is its field's value, which is not text; its one piece of text is the
    // note its button shows for a second. Until 2026-12-18 a description or a link preview read
    // «Copied!!» where the value was. A Secret is drawn with the same field (MacroSecret), and
    // nothing of it is text: it goes first, so that what is left is every Copyable.
    document.select("span.MacroSecret").remove()
    document.select("span.MacroCopyable").asScala.foreach(copyable => copyable.replaceWith(new TextNode(copyable.select("input").attr("value"))))
    document
  }

  /**
   * One block's failure stays in that block. Until 2026-09-26 an exception here went all the way
   * up and the whole page answered 500 -- an empty `#!Map`, a `#!Vim` block that could not run vi,
   * each took every other block on the page down with it. The owner decided a block that cannot
   * render shows an error box where it stands, like a block whose interpreter is not found, and
   * the page around it lives. The exception is logged in full; the box names it.
   */
  def render(interpreter: TraitInterpreter, content: String)(implicit wikiContext: ContextWikiPage): String =
    render(interpreter, PageContent(content))

  def render(interpreter: TraitInterpreter, pageContent: PageContent)(implicit wikiContext: ContextWikiPage): String =
    try interpreter.toHtmlString(pageContent)
    catch {
      case e: RenderLimit.Exceeded => throw e
      case NonFatal(e) =>
        logger.error(s"#!${interpreter.name} failed on page '${wikiContext.name}'", e)
        MacroError.toHtmlString(s"#!${interpreter.name} failed - $e")
    }

  override def toSeqLink(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] =
    read(pageContent)(_.toSeqLink(pageContent))

  override def toSeqSchemaOrg(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): Seq[CalculatedSchemaOrg] =
    read(pageContent)(_.toSeqSchemaOrg(pageContent))

  /**
   * What `f` reads off one block, its links or its schema.org values. A block that fails has none,
   * and the rest of the page keeps its own, as it is drawn (`render`). Until 2026-12-26 the
   * exception went all the way up here: a page whose one `#!Table` had a quote that was never closed
   * was drawn with an error box in the table's place, and no link or value of it was ever stored.
   */
  private def read[A](pageContent: PageContent)(f: TraitInterpreter => Seq[A])(implicit wikiContext: ContextWikiPage): Seq[A] = limited(
    getInterpreter(pageContent).map { interpreter =>
      try f(interpreter)
      catch {
        case e: RenderLimit.Exceeded => throw e
        case NonFatal(e) =>
          logger.error(s"#!${interpreter.name} on page '${wikiContext.name}' could not be read", e)
          Seq()
      }
    }.getOrElse(Seq())
  )(_ => Seq())
}
