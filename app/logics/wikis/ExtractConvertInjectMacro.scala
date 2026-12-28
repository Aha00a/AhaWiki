package logics.wikis

import logics.wikis.RenderLimit.LimitedPattern
import logics.wikis.interpreters.InterpreterWiki
import logics.wikis.macros._
import models.ContextWikiPage
import models.tables.CalculatedLink

import com.aha00a.commons.Implicits._
import play.api.Logging

import scala.util.control.NonFatal
import scala.util.matching.Regex

object ExtractConvertInjectMacro extends Logging {
  private val mapMacros: Map[String, TraitMacro] = Seq(

    MacroSiteName,
    MacroUptime,

    MacroBr,
    MacroColorCode,
    MacroHtml,
    MacroImage,
    MacroAttachment,
    MacroRuby,
    MacroTrivial,
    MacroCopyable,
    MacroSecret,
    MacroKbd,
    MacroSparkline,
    MacroCheckBox,

    MacroNavigation,
    MacroPageList,
    MacroTitleIndex,
    MacroRecentChanges,
    MacroWikiStatistics,
    MacroAhaWikiSiteList,
    MacroThemes,

    MacroAdjacentPages,
    MacroPageMap,
    MacroNearbyPlaces,
    MacroTwinPages,
    MacroSimilarPages,
    MacroBacklinks,
    MacroYears,

    MacroPageCount,
    MacroPercentLinkTitle,

    MacroEmbed,
    MacroInclude,

    MacroCalendar,
    MacroInlineDays,

    MacroDayHeader,
    MacroLinkDate,
    MacroAroundThisDay,
    MacroWeekdayName,
    MacroMonthName,
    MacroNavigationYearMonth,
    MacroNavigationYear,


    MacroPeriod,

    MacroError,
    MacroInfo,
    MacroSuccess
  ).map(m => m.name -> m).toMap ++ Map("CB" -> MacroCheckBox)

  val macroNames: Seq[String] = mapMacros.keys.toSeq.sorted

  /**
   * One macro's failure stays in that macro, for the reason Interpreters.render gives for blocks:
   * `[[Image]]` with a null argument and `[[WeekdayName(2026-13-45)]]` each answered 500 for the
   * whole page until they were fixed one by one. The next such macro shows its error box instead.
   */
  def render(theMacro: TraitMacro, argument: String)(implicit wikiContext: ContextWikiPage): String =
    try RenderLimit.whole(theMacro.toHtmlString(argument))
    catch {
      case e: RenderLimit.Exceeded => throw e
      case NonFatal(e) =>
        logger.error(s"[[${theMacro.name}]] failed on page '${wikiContext.name}'", e)
        MacroError.toHtmlString(s"[[${theMacro.name}($argument)]] failed - $e")
    }

  /** One macro asked for its links, in RenderLimit's characters. */
  private val CostOfAsking = 500

  /** The links one macro makes. One that fails has none, and the rest of the page keeps its own (`render`). */
  private def links(theMacro: TraitMacro, argument: String)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] = {
    RenderLimit.spend(CostOfAsking)
    try theMacro.toSeqLink(argument)
    catch {
      case e: RenderLimit.Exceeded => throw e
      case NonFatal(e) =>
        logger.error(s"The links of [[${theMacro.name}]] failed on page '${wikiContext.name}'", e)
        Seq()
    }
  }

  /**
   * What every macro's HTML is wrapped in, which the stylesheets select by. Here so that a caller
   * that draws a macro's HTML without writing the macro into markup -- HtmlPlaceholders says why
   * one would -- gets the same element.
   */
  def wrap(theMacro: TraitMacro, body: String): String = wrap(theMacro.name, theMacro.isBlock, body)

  private def wrap(name: String, isBlock: Boolean, body: String): String =
    if (isBlock) s"""<div class="Macro BlockMacro $name">$body</div>"""
    else s"""<span class="Macro InlineMacro $name">$body</span>"""

  /** A name that is no macro is wrapped as an inline one: the error box that says so. */
  private def wrapByName(name: String, body: String): String =
    wrap(name, mapMacros.get(name).exists(_.isBlock), body)
}

class ExtractConvertInjectMacro extends ExtractConvertInject {
  val regex: Regex =
    """(?x)
      \[\[
        (\w*)
        (?:
          \(
            (.*?)
          \)
        )?
      ]]""".limited

  override def extract(s: String): String = {
    //noinspection ScalaUnusedSymbol
    regex.replaceAllIn(s, _ match {
      case a@regex(name, argument) =>
        val uniqueKey = getUniqueKey
        arrayBuffer += uniqueKey -> a.group(0)
        uniqueKey
      case _ => "error"
    })
  }

  // The argument group is optional, so `[[Kbd]]` -- no parentheses at all -- matches with a null
  // argument where `[[Kbd()]]` gives "". A macro that reads its argument then threw a
  // NullPointerException, which nothing caught, so the whole page answered 500: Image, Attachment,
  // Copyable, Embed and Kbd all did until 2026-09-25. Writing the macro without parentheses is an
  // ordinary thing to type, and it means the same as writing them empty.
  private def argumentOrEmpty(argument: String): String = Option(argument).getOrElse("")

  override def convert(s: String)(implicit wikiContext: ContextWikiPage): String = s match {
    case regex(name, argumentOrNull) =>
      val argument = argumentOrEmpty(argumentOrNull)
      val result = ExtractConvertInjectMacro.mapMacros.get(name).map(ExtractConvertInjectMacro.render(_, argument)).getOrElse {
        // Set and Get were handled here, outside mapMacros -- which is why neither ever appeared
        // in the editor's completion list or in the "Available Macros" list below, though both
        // worked. Removed 2026-09-08 for the #!var directive and {{name}}; see the Variable page.
        // The call is quoted as text (MacroColoredMessageBox): until 2026-12-01 a call of a macro
        // that is none put its argument on the page as markup.
        val macroErrorResult = MacroError.toHtmlString(s"$s - Macro not found.")
        wikiContext.renderingMode match {
          case RenderingMode.Normal =>
            macroErrorResult
          case RenderingMode.Preview =>
            val linkAhaWikiSyntaxMacro = InterpreterWiki.inlineToHtmlString("[https://wiki.aha00a.com/w/AhaWikiSyntaxMacro AhaWikiSyntaxMacro]")
            val macroList = InterpreterWiki.inlineToHtmlString(ExtractConvertInjectMacro.mapMacros.keys.toSeq.sorted.mkString(", "))
            val macroInfoResult = MacroInfo.html(Seq(
              "Available Macros",
              macroList,
              linkAhaWikiSyntaxMacro
            ).mkString("<br/>"))
            macroErrorResult + macroInfoResult
        }
      }
      // Set rendered to "" and was left unwrapped so it emitted nothing at all; with it gone,
      // every macro is wrapped.
      wrapMacro(name, result)
    case _ => "error"
  }

  private def wrapMacro(name: String, body: String): String = ExtractConvertInjectMacro.wrapByName(name, body)

  /**
   * Each macro drawn in its place. What one makes is on no line of the page -- a list's headings, say --
   * unless the macro knows of what page it is (MacroInclude, MacroInlineDays).
   */
  override def inject(s: String)(implicit wikiContext: ContextWikiPage): String =
    if (arrayBuffer.isEmpty) s else super.inject(s)(wikiContext.standing(TextSource.Nowhere))

  def isBlockToken(token: String): Boolean = {
    extracted(token).exists {
      case regex(name, _) => ExtractConvertInjectMacro.mapMacros.get(name).exists(_.isBlock)
      case _ => false
    }
  }

  def toSeqLink()(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] = {
    arrayBuffer.map(_._2).flatMap {
      case regex(name, argumentOrNull) => ExtractConvertInjectMacro.mapMacros.get(name)
        .map(ExtractConvertInjectMacro.links(_, argumentOrEmpty(argumentOrNull)))
        .getOrElse(Seq())
      case _ => Seq()
    }.toSeq
  }

}
