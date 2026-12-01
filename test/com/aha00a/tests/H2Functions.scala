package com.aha00a.tests

import anorm.SQL

import java.sql.Connection
import java.sql.Timestamp
import java.time.LocalDateTime
import scala.util.matching.Regex

/**
 * MySQL functions H2 does not have, which the app's SQL calls. TestSchema.createAll creates them
 * after the tables, for every spec.
 *
 * `DATE_FORMAT` is the one so far. Several queries the app runs format a time with it, and until
 * 2026-12-01 no spec could pass one. `Attachment.selectByObjectKey` is among them, and every request
 * that deletes an attachment runs it. So is `Attachment.selectUploadedByPage`, the first query of a
 * page calculation (`PageLogic.calculate`): in every spec the calculation stopped there, and what it
 * does after -- terms, similar pages, links, schema.org rows -- had never run in one. What running
 * it changed is on the wiki page Dev Testing, «H2 에 없는 MySQL 함수».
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
