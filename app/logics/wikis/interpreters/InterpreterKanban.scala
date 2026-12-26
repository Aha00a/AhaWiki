package logics.wikis.interpreters

import logics.wikis.RenderLimit.LimitedPattern
import models.{ContextWikiPage, PageContent}
import models.tables.CalculatedLink

object InterpreterKanban extends TraitInterpreter {
  // As `parseKanbanText` of public/js/AhaWiki.Kanban.js reads them.
  private val regexList = """^===\s+(.+)$""".limited
  private val regexCard = """^====\s+(.+?)(?:\s+====(?:\s+[#.].+)?)?$""".limited
  private val regexSection = """^=====\s+(Description|Property|Activity)\s*$""".limited

  override def toHtmlString(content: String)(implicit wikiContext: ContextWikiPage): String = {
    val pageContent = PageContent(content)
    val id = com.aha00a.commons.utils.UuidUtil.newString
    val shebangLine = pageContent.shebang.mkString(" ")
    views.html.Wiki.InterpreterKanban(id, pageContent.content, shebangLine).toString()
  }

  /**
   * What a board shows, in a line: «Doing: Pictures, Prices · Done: Colours». A card's own text, its
   * properties and what was done to it are in the dialog it opens, and an empty list says nothing.
   */
  def titles(source: String): String = {
    case class CardList(title: String, cards: Vector[String])
    source.linesIterator.foldLeft((Vector.empty[CardList], false)) {
      case ((lists, _), regexList(title)) => (lists :+ CardList(title.trim, Vector.empty), false)
      case ((lists, _), regexSection(section)) => (lists, section == "Description")
      // In a card's description a line like a card's is the description's, as it is on the board.
      case ((lists :+ list, false), regexCard(title)) => (lists :+ list.copy(cards = list.cards :+ title.trim), false)
      case (state, _) => state
    }._1.filter(_.cards.nonEmpty).map(list => s"${list.title}: ${list.cards.mkString(", ")}").mkString(" · ")
  }

  override def toSeqLink(content: String)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] = {
    val pageContent = PageContent(content)
    InterpreterWiki.toSeqLink(pageContent.content)
  }
}
