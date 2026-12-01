package com.aha00a.tests

import anorm.SQL

import java.sql.Connection
import java.sql.Timestamp
import java.time.LocalDateTime
import scala.util.matching.Regex

/**
 * MySQL functions H2 does not have, for a spec whose requests run SQL that calls one. A spec asks
 * for them with `createAliases()` after TestSchema.createAll.
 *
 * `DATE_FORMAT` is the one so far. Several queries the app runs format a time with it, and until
 * 2026-12-01 no spec could pass one: `Attachment.selectByObjectKey` is among them, and every
 * request that deletes an attachment runs it (WikiAttachmentDeleteSpec).
 *
 * Not given to every spec, because of what it would change. `PageLogic.calculate` starts with a
 * page's representative image, which runs `Attachment.selectUploadedByPage`; without the function
 * that throws, and the rest of the calculation -- terms, similar pages, links, schema.org rows --
 * has never run in a spec. With it the calculation runs to the end, and a spec that renders a page
 * twice while a calculation queued earlier is still running gets two different pages:
 * SingleConnectionRenderSpec's map does. Letting the calculation run in every spec is its own
 * change; wiki page Dev Testing.
 */
object H2Functions {
  def createAliases()(implicit connection: Connection): Unit =
    SQL("CREATE ALIAS IF NOT EXISTS DATE_FORMAT FOR 'com.aha00a.tests.H2Functions.dateFormat'").execute()

  private val specifier: Regex = """%(.)""".r

  // The letters the app writes. Another one fails by name rather than formatting as something else.
  private val fields: Map[Char, LocalDateTime => String] = Map(
    'Y' -> (time => f"${time.getYear}%04d"),
    'm' -> (time => f"${time.getMonthValue}%02d"),
    'd' -> (time => f"${time.getDayOfMonth}%02d"),
    'H' -> (time => f"${time.getHour}%02d"),
    'i' -> (time => f"${time.getMinute}%02d"),
    's' -> (time => f"${time.getSecond}%02d"),
  )

  def dateFormat(value: Timestamp, format: String): String =
    if (value == null || format == null) null
    else {
      val time = value.toLocalDateTime
      specifier.replaceAllIn(format, m => Regex.quoteReplacement(
        fields.getOrElse(m.group(1).head, throw new IllegalArgumentException(s"DATE_FORMAT %${m.group(1)} is not given to the specs' H2"))(time)))
    }
}
