package logics.wikis.interpreters

import com.aha00a.commons.Implicits._
import logics.wikis.RenderLimit
import logics.wikis.macros.MacroError
import models.{PageContent, ContextWikiPage}
import play.api.Logging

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

  private def interpreterName(content: String): Option[String] = {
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

  override def toHtmlString(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): String = limited(
    getInterpreter(pageContent)
      .map(render(_, pageContent))
      .getOrElse(MacroError.html(s"Interpreter not found.<br/><pre>${s"[[[${pageContent.raw}]]]".escapeHtml()}</pre>"))
  )(notDrawn)

  override def toText(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): String = limited(super.toText(pageContent))(_ => "")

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
