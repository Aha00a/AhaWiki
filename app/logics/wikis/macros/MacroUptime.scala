package logics.wikis.macros

import models.ContextWikiPage

import java.lang.management.ManagementFactory
import java.time.format.DateTimeFormatter
import java.time.{Instant, ZoneOffset}

object MacroUptime extends TraitMacro {
  private val outputFormatter: DateTimeFormatter = DateTimeFormatter.ISO_INSTANT

  /**
   * When this process started. What the macro writes -- and a part of the key the footer is kept
   * under (AhaWikiCache.Footer), since a footer that says when the server started was drawn by one
   * process and is wrong in the next.
   */
  lazy val startedAt: Instant = Instant.ofEpochMilli(ManagementFactory.getRuntimeMXBean.getStartTime)

  override def toHtmlString(argument: String)(implicit wikiContext: ContextWikiPage): String = {
    outputFormatter.format(startedAt.atOffset(ZoneOffset.UTC))
  }
}
