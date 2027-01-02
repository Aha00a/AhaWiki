package logics.wikis.interpreters

import java.io.StringReader
import java.math.{BigDecimal => JBigDecimal, RoundingMode}

import com.aha00a.commons.Implicits._
import com.aha00a.commons.utils.Using
import logics.wikis.RenderLimit
import logics.wikis.RenderLimit.LimitedPattern
import logics.wikis.TablesorterMarkup
import logics.wikis.TextSource
import models.{PageContent, ContextWikiPage}
import org.supercsv.io.CsvListReader
import org.supercsv.prefs.CsvPreference

import scala.jdk.CollectionConverters._
import scala.util.Try
import scala.util.matching.Regex

object InterpreterTable extends TraitInterpreter {

  import models.tables.CalculatedLink

  val regexShebang: Regex = """([ct]sv)(?:\s+(\d+)(?:\s+(\d+))?)?(?:\s+(.+))?""".limited

  private val regexCssClassToken: Regex = """^[A-Za-z0-9_-]+$""".limited
  private val regexBlockHeading: Regex = """^(={1,6})(>)?\s+.+""".limited
  private val regexBlockHr: Regex = """^[-=]{4,}$""".limited
  private val regexBlockList: Regex = """^\s+([*-]|\S+\.)\s+.+""".limited
  private val regexBlockHtmlLine: Regex = """^\s*</?(Columns|div|span)(?:\s+[^>]*)?>\s*$""".limited
  private val defaultCellValue = ""

  // A cell that holds a number, as a spreadsheet writes one: an optional sign, an optional
  // currency mark, digits with or without thousands separators, an optional fraction, and an
  // optional unit on the end -- a percent sign, 원, 명, kg, up to eight letters or marks, with
  // or without a space. Accounting's "(1,234)" is a negative. "65,438,723", "-7%", "₩1,200.50",
  // "+3", "35명" and "12.5kg" are numbers; "1,23", "12 000", ".5", "1e5" and "2024년 3월" are not.
  // The comma is a thousands separator, as it is in the sheets these tables are pasted from.
  //
  // What counts here has to sort the same way in the browser: the header of a numeric column
  // names tablesorter's digit parser (thOpen below), which strips everything but digits, the
  // ASCII sign, parentheses and the separators before it reads the value. That is why the
  // Unicode minus (U+2212) is not a sign here -- tablesorter would drop it and sort −3 as 3 --
  // and why a sign and parentheses cannot both appear: "-(1,234)" is text to that parser.
  // test/table.number-contract.test.mjs runs that parser over test/table-number-spellings.tsv.
  private val regexNumber: Regex = """^(?:([+\-])|(\())?[$€£¥₩]?((?:\d{1,3}(?:,\d{3})+|\d+)(?:\.\d+)?)(\))?(?:\s*[\p{L}%‰℃°]{1,8})?$""".limited

  // What a numeric column may hold besides numbers and stay numeric: nothing, or the mark a
  // spreadsheet leaves for "no value" -- "#N/A" is what Excel pastes for a lookup that found
  // nothing. Any other text makes the column text.
  private val placeholders: Set[String] = Set("", "-", "–", "—", "n/a", "#n/a")

  /**
   * Which columns one comma-separated item of `bar=` or `heat=` names. What it was written as is kept, because
   * a number or a span that names no position in the table is tried as header text instead.
   */
  sealed trait ScaleColumns { def written: String }
  object ScaleColumns {
    /** `all`: every numeric column, each on its own scale. */
    case object All extends ScaleColumns { val written = "all" }
    /** `2`: the column in that 1-based position. */
    case class Position(n: Int, written: String) extends ScaleColumns
    /** `2-4`: the columns from one position to the other, sharing one scale. */
    case class Span(from: Int, to: Int, written: String) extends ScaleColumns
    /** `Revenue`: the columns whose first header row says this, case aside. */
    case class Header(written: String) extends ScaleColumns

    private val regexSpan: Regex = """(\d+)-(\d+)""".limited

    def of(written: String): ScaleColumns = written match {
      case "all" => All
      case regexSpan(from, to) => (from.toIntOption, to.toIntOption) match {
        case (Some(f), Some(t)) => Span(f, t, written)
        case _ => Header(written)
      }
      case _ if written.forall(_.isDigit) => written.toIntOption.map(Position(_, written)).getOrElse(Header(written))
      case _ => Header(written)
    }
  }

  /**
   * One item of `bar=` or `heat=`: the columns, and the range their bars or colours are drawn on
   * when the author gives one (`2:0:100`) instead of letting the values decide. The two options
   * name columns the same way so that an author learns one syntax.
   */
  case class ScaleRule(columns: ScaleColumns, range: Option[(Double, Double)])
  object ScaleRule {
    // The range is the last two `:` fields, and only when both read as numbers -- with the cell's
    // own rules, so `0:100%` is the same range as `0:100`. Otherwise the whole item names columns:
    // a header may hold a colon.
    def of(item: String): ScaleRule = item.split(":", -1).toSeq match {
      case init :+ lo :+ hi if init.nonEmpty =>
        (parseNumber(lo), parseNumber(hi)) match {
          case (Some(l), Some(h)) => ScaleRule(ScaleColumns.of(init.mkString(":")), Some((l, h)))
          case _ => ScaleRule(ScaleColumns.of(item), None)
        }
      case _ => ScaleRule(ScaleColumns.of(item), None)
    }
  }

  /**
   * The shebang, parsed: `#!Table tsv [thRow] [thColumn] [options and classes...]`.
   *
   * Among the trailing words, one with `=` is an option and the rest are CSS classes for the
   * table. Until 2026-11-02 a word with `=` was dropped by `sanitizeClasses`, so claiming it as
   * an option changes no table that rendered before. `bar=` names the columns that get a data
   * bar and `heat=` those that get a colour scale: `all` for every numeric column, or `2,3` by
   * 1-based column number, or `Revenue` by header text, `2-4` for columns sharing one scale, and
   * any of those with `:lo:hi` for a range of the author's. A header with a space in it cannot be
   * named -- the shebang is split on whitespace -- so the number is the general form. `tag=` names
   * columns the same way, without `all` and without a range: see [[Tag]]. `good=`, `warn=`, `bad=`
   * and `muted=` name no column but words, which are chips of that tone wherever a cell is one of
   * them (`tones`, a word to its tone): see [[Tag.own]].
   */
  case class Shebang(csvPreference:CsvPreference, thRow:Int, thColumn:Int, classes:Option[String], bars:Seq[ScaleRule], heats:Seq[ScaleRule], tags:Seq[ScaleColumns] = Seq.empty, tones:Map[String, String] = Map.empty) {
    def getClasses: String =
      (Seq("wikiTableSimple", "tablesorter") ++ classes.toSeq.flatMap(_.split("""\s+""")).map(normalizeClassToken))
        .distinct
        .mkString(" ")
  }

  private def normalizeClassToken(token: String): String = token match {
    case "simpleTable" => "wikiTableSimple"
    case _ => token
  }

  private def sanitizeClasses(tokens: Seq[String]): Option[String] = Some(tokens
    .filter(token => regexCssClassToken.matches(token))
    .map(normalizeClassToken)
    .distinct
    .mkString(" ")
  ).filter(_.nonEmpty)

  // The key is matched case aside, like the interpreter's own name: `Bar=all` was neither an
  // option nor a class, and vanished without a word.
  private def parseRules(tokens: Seq[String], option: String): Seq[ScaleRule] = tokens
    .collect { case s"$key=$columns" if key.equalsIgnoreCase(option) => columns.split(",").toSeq.map(_.trim).filter(_.nonEmpty) }
    .flatten
    .map(ScaleRule.of)

  private def csvPreferenceFrom(format: String): Option[CsvPreference] = format match {
    case "tsv" => Some(CsvPreference.TAB_PREFERENCE)
    case "csv" => Some(CsvPreference.STANDARD_PREFERENCE)
    case _ => None
  }

  private def normalizeCell(value: String): String = Option(value).getOrElse(defaultCellValue)

  /**
   * The number a cell holds, if it holds one. "1,234" is 1234, "-7%" is -7, "(1,234)" is -1234.
   * A string of digits too long for a Double reads as infinity, which the bar arithmetic would
   * turn into NaN percentages; it is not a number here.
   */
  def parseNumber(cell: String): Option[Double] = normalizeCell(cell).trim match {
    case regexNumber(sign, open, digits, close) if (open == null) == (close == null) =>
      Try(digits.replace(",", "").toDouble).toOption
        .filter(v => !v.isInfinite)
        .map(v => if (sign == "-" || open != null) -v else v)
    case _ => None
  }

  private def isPlaceholder(cell: String): Boolean = placeholders.contains(normalizeCell(cell).trim.toLowerCase)

  /** A column is numeric when at least one body cell is a number and no body cell is anything else. */
  private def isNumericColumn(bodyCells: Seq[String]): Boolean = {
    val values = bodyCells.filterNot(isPlaceholder)
    values.nonEmpty && values.forall(cell => parseNumber(cell).isDefined)
  }

  /**
   * Where a column's bars start and end. Each bar runs from the anchor to the value: zero, or the
   * end of the range nearest zero when zero is outside it -- `0:100` and `50:100` both start at
   * the left edge. A range that holds both signs puts zero on a shared axis, and a value below
   * zero runs left from it. Values outside the range stop at its edge.
   */
  private case class BarScale(lo: Double, hi: Double) {
    private val span: Double = hi - lo
    private def position(value: Double): Double = (value - lo) / span * 100
    private val anchor: Double = position(math.max(lo, math.min(hi, 0)))

    // Both signs in the range: zero is somewhere inside the cell, and Excel marks it with an
    // axis line in every cell of the column.
    def diverging: Boolean = lo < 0 && hi > 0

    def style(value: Double): String = {
      val at = position(value)
      val (start, end) = if (at >= anchor) (anchor, at) else (at, anchor)
      s"--bar-start:${percent(start)};--bar-end:${percent(end)}"
    }
  }

  // A range a scale can be drawn on: low below high, and not so wide that the width is infinite --
  // two finite values near the ends of a Double are infinitely far apart, and every bar or colour
  // on that scale would be nothing. A range of the author's whose low end is not below its high
  // end draws nothing -- Excel has no reversed bar or scale either, and the CSS draws one way.
  private def isUsableRange(lo: Double, hi: Double): Boolean = {
    val span = hi - lo
    span > 0 && span < Double.PositiveInfinity
  }

  private object BarScale {
    private def finite(lo: Double, hi: Double): Option[BarScale] = Some(BarScale(lo, hi)).filter(_ => isUsableRange(lo, hi))

    /**
     * Excel's default rule: proportional to the value, from zero, so the largest value fills
     * its cell. A column of one repeated value runs from zero and fills it; a column of zeros
     * has no range and no bars.
     */
    def of(values: Seq[Double]): Option[BarScale] =
      if (values.isEmpty) None else finite(math.min(values.min, 0), math.max(values.max, 0))

    /**
     * The author's range: Excel's "Number" minimum and maximum. It is the only way to keep 27%
     * from filling its cell in a column of ratios whose largest value is 27%.
     */
    def explicit(lo: Double, hi: Double): Option[BarScale] = finite(lo, hi)
  }

  /**
   * How strongly a cell of a `heat=` column is coloured: Excel's two-colour scale, from nothing at
   * the low end of the range to the full colour at the high end. Unlike a bar, it is not measured
   * from zero: left to the values, the range runs from the column's smallest value to its largest,
   * which is what lets a column of 92..98 show its spread at all. One outlier flattens the rest;
   * the author's range is the answer to that, as it is for bars. A column of one repeated value
   * has no range and no colour.
   */
  private case class HeatScale(lo: Double, hi: Double) {
    def style(value: Double): String = s"--heat:${fraction((value - lo) / (hi - lo))}"
  }

  private object HeatScale {
    private def finite(lo: Double, hi: Double): Option[HeatScale] = Some(HeatScale(lo, hi)).filter(_ => isUsableRange(lo, hi))
    def of(values: Seq[Double]): Option[HeatScale] = if (values.isEmpty) None else finite(values.min, values.max)
    def explicit(lo: Double, hi: Double): Option[HeatScale] = finite(lo, hi)
  }

  /**
   * `tag=` (2026-11-18): each cell of the column drawn as a chip whose colour stands for its value,
   * as Notion draws a select column. For a status column -- 충족, 보강, 예외 in a checklist -- that a
   * colour scale cannot help with, since its values are words.
   *
   * The colour is chosen here, the same on every site and in every table: words whose meaning is
   * plain get a tone (good, warn, bad, muted), and any other value a hue worked out from the word
   * itself, so the same word is the same colour wherever it appears -- which is what lets a second
   * table listing the values serve as their legend. There is no way to choose: the owner prefers one
   * fixed set to a setting (as with the class colours, logics.PageColor).
   *
   * The words match whole, case aside. 충족기재 is not 충족: a prefix rule would also have read
   * 완료예정 as done. A worked-out hue can land near a tone's; it means nothing there. N/A and "-"
   * get no chip rather than a muted one: they are the placeholders a numeric column skips.
   *
   * `all` names nothing: a chip is for a column of a few repeated values, and `all` would chip every
   * column of prose. A column of numbers can be tagged -- 200, 404 -- and keeps its alignment.
   */
  private[interpreters] object Tag {
    val tones: Map[String, Seq[String]] = Map(
      "good" -> Seq("충족", "양호", "완료", "통과", "정상", "적합", "성공", "ok", "pass", "passed", "done", "yes"),
      "warn" -> Seq("보강", "주의", "미흡", "진행", "진행중", "진행 중", "부분", "검토", "warning", "partial", "wip", "in progress"),
      "bad" -> Seq("취약", "실패", "부적합", "미충족", "위험", "불가", "fail", "failed", "error", "no"),
      "muted" -> Seq("예외", "제외", "해당없음", "해당 없음", "보류", "skip", "skipped"),
    )
    private val toneOf: Map[String, String] = tones.toSeq.flatMap { case (tone, words) => words.map(_ -> tone) }.toMap

    /** What a cell is looked up by: its text, the space around it and its case aside. */
    private def key(cell: String): String = normalizeCell(cell).trim.toLowerCase(java.util.Locale.ROOT)

    /**
     * The tones, as a table's first line names them for words of its own (2027-01-02): `good=O warn=△ bad=X`.
     *
     * The list above holds words that mean one thing in any table. Most do not: 있음 is good of a feature
     * and bad of a fault, and a table of O and X has marks the list could not know. So the table says it,
     * and the engine is not taught one page's vocabulary -- the owner asked whether hard-coding 있음 and
     * 없음 was right, and it was not. The tones are the four the list has, so a stylesheet draws both.
     *
     * Such a word is a chip wherever a cell is it, whole: it names no column. A table turned on its side
     * has a product to a column and its marks in all of them, and `tag=` would chip every other cell of
     * those columns too, in a hue that means nothing. In a `tag=` column the table's word is the tone
     * the cell gets, whatever the list says of it. A word with a space in it cannot be named: the first
     * line is split on them.
     */
    val toneKeys: Seq[String] = Seq("good", "warn", "bad", "muted")

    /** The words a first line gives tones to, each to its tone; the later wins where one is named twice. */
    def own(tokens: Seq[String]): Map[String, String] = tokens.flatMap {
      case s"$option=$words" => toneKeys.find(_.equalsIgnoreCase(option)).toSeq.flatMap(tone => words.split(",").toSeq.map(key).filter(_.nonEmpty).map(_ -> tone))
      case _ => Seq.empty
    }.toMap

    /** The chip of a cell that is one of the table's own words. */
    def ofOwn(own: Map[String, String], cell: String): Option[(String, Option[String])] =
      if (own.isEmpty) None else own.get(key(cell)).map(tone => (s"tag $tone", None))

    /**
     * The hues a word that is no tone may get: four, 45 degrees apart, between cyan and magenta.
     * Not the whole circle: a word that means nothing must not look like a warning, and the tones
     * sit at 25 (bad), 85 (warn) and 150 (good) in _wiki_table.less -- the first version spread
     * twelve hues around and gave 운영 an orange between 보강 and 취약. Six in the same span put
     * neighbours 30 degrees apart, too close to tell on a pale chip.
     */
    val hues: Seq[Int] = Seq(195, 240, 285, 330)

    /**
     * The classes and the style of a tagged cell, or None for one with nothing to tag. The hue is
     * picked by the word's String.hashCode, which Java fixes, so a word keeps its colour from one
     * release to the next.
     */
    def of(cell: String): Option[(String, Option[String])] = {
      val word = key(cell)
      if (word.isEmpty || isPlaceholder(word)) None
      else toneOf.get(word) match {
        case Some(tone) => Some((s"tag $tone", None))
        case None => Some(("tag", Some(s"--tag-hue:${hues(Math.floorMod(word.hashCode, hues.size))}")))
      }
    }
  }

  // A number from 0 to 1 with three decimals, for the stylesheet to multiply an opacity by.
  private def fraction(ratio: Double): String =
    JBigDecimal.valueOf(math.max(0, math.min(1, ratio))).setScale(3, RoundingMode.HALF_UP).toPlainString

  // One decimal, a dot whatever the locale, "100.0%" at the far end and never past it: floating
  // point can put the far end at 100.00000000000001. Only numbers reach style="".
  private def percent(ratio: Double): String =
    JBigDecimal.valueOf(math.max(0, math.min(100, ratio))).setScale(1, RoundingMode.HALF_UP).toPlainString + "%"

  /**
   * What the table knows about its columns before it draws a cell: which columns are numeric, and
   * for those named by `bar=` and `heat=`, the scales their bars and colours are drawn on. Header
   * rows and header columns take no part; a header column of years stays a header.
   */
  private case class Columns(numeric: Set[Int], barScales: Map[Int, BarScale], heatScales: Map[Int, HeatScale], tagged: Set[Int], tones: Map[String, String] = Map.empty) {
    // The header of a numeric column is right-aligned over its digits (`numeric`) and names
    // tablesorter's parser (`sorter-digit`). Left to guess, tablesorter reads the first body cell
    // whose text is not empty and sorts the column as text when that cell is "-", "₩1,200" or
    // "35명" -- 9 before 10, however many numbers follow. The digit parser it is told to use
    // strips everything but digits, sign, parentheses and separators, so it reads every spelling
    // parseNumber accepts. Header-column cells in body rows are never numeric (numeric starts at
    // thColumn), so one helper serves both kinds of <th>.
    def thOpen(columnIndex: Int): String =
      if (numeric.contains(columnIndex)) """<th class="numeric sorter-digit">""" else "<th>"

    def tdOpen(columnIndex: Int, cell: String): String = {
      val (classes, dataText, styles): (Seq[String], Boolean, Seq[String]) =
        if (!numeric.contains(columnIndex)) (Seq.empty, false, Seq.empty)
        else parseNumber(cell) match {
          // A placeholder in a numeric column. tablesorter reads data-text before the cell's text,
          // an empty one included, so the empty attribute makes it skip the cell when it looks for
          // a parser and sort the cell last with the other empties, ascending or descending. Number
          // cells carry no data-text: the filter widget matches typed text against the same
          // attribute, and "65,438" has to find the cell that shows it.
          case None => (Seq("numeric"), true, Seq.empty)
          case Some(value) =>
            val bar = barScales.get(columnIndex)
            val heat = heatScales.get(columnIndex)
            val classes = "numeric" +:
              (bar.toSeq.flatMap(scale => "dataBar" +: (Seq("negative").filter(_ => value < 0) ++ Seq("axis").filter(_ => scale.diverging))) ++
                heat.map(_ => "heat"))
            (classes, false, bar.map(_.style(value)).toSeq ++ heat.map(_.style(value)))
        }
      // A word the table gave a tone is a chip in any column, and in a tagged one before the list's.
      val tag = Tag.ofOwn(tones, cell).orElse(if (tagged.contains(columnIndex)) Tag.of(cell) else None)
      val allClasses = classes ++ tag.map(_._1)
      val allStyles = styles ++ tag.flatMap(_._2)
      "<td" +
        (if (allClasses.isEmpty) "" else s""" class="${allClasses.mkString(" ")}"""") +
        (if (dataText) """ data-text=""""" else "") +
        (if (allStyles.isEmpty) "" else s""" style="${allStyles.mkString(";")}"""") +
        ">"
    }
  }

  private object Columns {
    def of(shebang: Shebang, rows: Seq[Seq[String]]): Columns = {
      val body = rows.drop(shebang.thRow)
      val width = rows.map(_.size).maxOption.getOrElse(0)
      // Each column is gone through whole, down the rows that do not reach it too.
      RenderLimit.spend(width.toLong * rows.size)
      def bodyCells(columnIndex: Int): Seq[String] = body.map(row => normalizeCell(row.getOrElse(columnIndex, defaultCellValue)))
      val numeric = (shebang.thColumn until width).filter(columnIndex => isNumericColumn(bodyCells(columnIndex)))

      // `bar=` names a column by number or by the text of its header -- the first row, when there
      // is a header row, as written. A number names the column in that position; one that names
      // no position is tried as header text, so a column headed "2024" can still be named. So is
      // a span whose ends are not both positions, from low to high: a header "2024-25" is named
      // by its text. A name that is no column, or a column that is not numeric, draws nothing.
      val header: Seq[String] = if (shebang.thRow > 0) rows.headOption.getOrElse(Seq.empty).map(cell => normalizeCell(cell).trim) else Seq.empty
      def byHeader(ref: String): Seq[Seq[Int]] = header.indices.filter(columnIndex => header(columnIndex).equalsIgnoreCase(ref)).map(Seq(_))
      def isPosition(n: Int): Boolean = n >= 1 && n <= width
      // Each rule names groups of columns; the columns of one group share a scale.
      def groups(columns: ScaleColumns): Seq[Seq[Int]] = columns match {
        case ScaleColumns.All => numeric.map(Seq(_))
        case ScaleColumns.Position(n, _) if isPosition(n) => Seq(Seq(n - 1))
        case ScaleColumns.Span(from, to, _) if isPosition(from) && isPosition(to) && from <= to => Seq(from - 1 until to)
        case other => byHeader(other.written)
      }
      val numericSet = numeric.toSet

      // A column named twice takes the scale of the more specific rule: a range of the author's
      // over a shared scale, a shared scale over one of its own. Between equals the later wins.
      // A range that draws nothing wins too -- `2:5:5` turns column 2's bars off.
      def rank(rule: ScaleRule): Int = if (rule.range.isDefined) 2 else rule.columns match {
        case _: ScaleColumns.Span => 1
        case _ => 0
      }
      // `bar=` and `heat=` resolve their rules alike; only how a scale is made differs.
      def scales[S](rules: Seq[ScaleRule])(of: Seq[Double] => Option[S], explicit: (Double, Double) => Option[S]): Map[Int, S] =
        rules.sortBy(rank).foldLeft(Map.empty[Int, Option[S]]) { (scales, rule) =>
          groups(rule.columns).map(_.filter(numericSet.contains)).filter(_.nonEmpty).foldLeft(scales) { (scales, group) =>
            val scale = rule.range match {
              case Some((lo, hi)) => explicit(lo, hi)
              case None => of(group.flatMap(columnIndex => bodyCells(columnIndex).flatMap(parseNumber)))
            }
            scales ++ group.map(_ -> scale)
          }
        }.collect { case (columnIndex, Some(scale)) => columnIndex -> scale }

      // `tag=` names columns as the other two do, header cells aside; `all` names none (Tag).
      val tagged = shebang.tags.filterNot(_ == ScaleColumns.All).flatMap(groups).flatten.filter(_ >= shebang.thColumn).toSet

      Columns(numericSet, scales(shebang.bars)(BarScale.of, BarScale.explicit), scales(shebang.heats)(HeatScale.of, HeatScale.explicit), tagged, shebang.tones)
    }
  }

  private def canRenderCellInline(value: String): Boolean = {
    value.nonEmpty &&
      !value.exists(c => c == '\n' || c == '\r') &&
      !value.contains("[[") &&
      !value.contains("`") &&
      !regexBlockHeading.matches(value) &&
      !regexBlockHr.matches(value) &&
      !regexBlockList.matches(value) &&
      !regexBlockHtmlLine.matches(value)
  }

  private def cellToHtml(value: String)(implicit wikiContext: ContextWikiPage): String = {
    val cell = normalizeCell(value)
    if (cell.isEmpty) {
      "<div></div>"
    } else if (canRenderCellInline(cell)) {
      s"<div><p>${InterpreterWiki.inlineToHtmlString(cell)}</p></div>"
    } else {
      InterpreterWiki.toHtmlString(cell)
    }
  }

  private def cellToSeqLink(value: String)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] = {
    val cell = normalizeCell(value)
    if (cell.isEmpty) {
      Seq()
    } else if (canRenderCellInline(cell)) {
      InterpreterWiki.extractLinkMarkup(cell).map(_.toLink(wikiContext.name)).filterNot(_.dst.startsWith("[")).toSeq
    } else {
      InterpreterWiki.toSeqLink(cell)
    }
  }

  def parseShebang(argument:Seq[String]): Option[Shebang] = argument.mkString(" ") match {
    case regexShebang(format, thRow, thColumn, trailing) =>
      // Split once; the classes and the options are read from the same words.
      val tokens: Seq[String] = Option(trailing).toSeq.flatMap(_.trim.split("""\s+""")).filter(_.nonEmpty)
      csvPreferenceFrom(format).map(csvPreference =>
        Shebang(csvPreference, thRow.toIntOrZero, thColumn.toIntOrZero, sanitizeClasses(tokens), parseRules(tokens, "bar"), parseRules(tokens, "heat"), parseRules(tokens, "tag").map(_.columns), Tag.own(tokens))
      )
    case _ => None
  }

  private def withShebangAndRows[T](content: String)(f: (Shebang, Seq[Seq[String]]) => T): Option[T] = {
    val pageContent: PageContent = PageContent(content)
    parseShebang(pageContent.argument).map(shebang => {
      Using(new CsvListReader(new StringReader(pageContent.content), shebang.csvPreference)) { listReader =>
        f(shebang, convert(listReader))
      }
    })
  }

  override def toHtmlString(content: String)(implicit wikiContext:ContextWikiPage): String = {
    withShebangAndRows(content) { (shebang, rows) =>
      val theadBuilder = new StringBuilder
      val tbodyBuilder = new StringBuilder
      // The cache is keyed by the cell's text, so it holds what the text becomes -- the inner
      // HTML -- and not the <td>, whose class and bar depend on the column the cell is in.
      val cellHtmlCache = scala.collection.mutable.HashMap.empty[String, String]
      // So one drawing may be of several cells, and none of them is said to be on a line of the page.
      val ofCells = wikiContext.standing(TextSource.Nowhere)
      def cachedCellToHtml(cell: String): String = RenderLimit.made(cellHtmlCache.getOrElseUpdate(normalizeCell(cell), cellToHtml(cell)(ofCells)))
      val columns = Columns.of(shebang, rows)

      rows.zipWithIndex.foreach { case (row, rowIndex) =>
        val rowBuilder = new StringBuilder
        row.zipWithIndex.foreach { case (cell, columnIndex) =>
          if (rowIndex < shebang.thRow || columnIndex < shebang.thColumn) {
            rowBuilder.append(columns.thOpen(columnIndex)).append(cachedCellToHtml(cell)).append("</th>")
          } else {
            rowBuilder.append(columns.tdOpen(columnIndex, cell)).append(cachedCellToHtml(cell)).append("</td>")
          }
        }

        if (rowIndex < shebang.thRow) {
          if (theadBuilder.nonEmpty) theadBuilder.append("\n")
          theadBuilder.append("<tr>").append(rowBuilder).append("</tr>")
        } else {
          if (tbodyBuilder.nonEmpty) tbodyBuilder.append("\n")
          tbodyBuilder.append("<tr>").append(rowBuilder).append("</tr>")
        }
      }

      val thead = theadBuilder.toString
      val tbody = tbodyBuilder.toString
      if(thead.isEmpty)
        s"""<table class="InterpreterTable ${shebang.getClasses}"><tbody>$tbody</tbody></table>"""
      else {
        // The filter row's place (TablesorterMarkup): a cell for each column the widest header row has,
        // as tablesorter counts them.
        val headerColumns = rows.take(shebang.thRow).map(_.size).maxOption.getOrElse(0)
        s"""<table class="InterpreterTable ${shebang.getClasses}"><thead>$thead${TablesorterMarkup.filterRowPlaceholder(headerColumns)}</thead><tbody>$tbody</tbody></table>"""
      }
    }.getOrElse("""Error: invalid table options. Use <code>#!table tsv [thRow] [thColumn] [bar=all] [classes]</code>.""")
  }

  /** One cell read, in RenderLimit's characters; what it becomes is counted where it is made. */
  private val CostOfCell = 50L

  def convert(reader: CsvListReader): Seq[Seq[String]] = {
    Iterator.continually(reader.read())
      .takeWhile(_ != null)
      .map { row => RenderLimit.spend(CostOfCell * row.size); row.asScala.toSeq }
      .toSeq
  }

  override def toSeqLink(content: String)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] = {
    withShebangAndRows(content) { (_, rows) =>
      rows.flatMap(_.flatMap(cellToSeqLink))
    }.getOrElse(Seq())
  }
}
