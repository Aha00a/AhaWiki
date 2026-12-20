package logics.wikis

/**
 * What a sortable table -- class `tablesorter`: a `#!Table` with a header row, a `#!Query` table,
 * `[[PageList]]`, a `#!Map`'s table -- carries for the filter row the page's scripts give it.
 *
 * tablesorter's filter widget adds a row of inputs under the headings when the page's scripts set
 * the table up, which is after the page has been drawn: until 2026-12-21 everything under such a
 * table moved down by that row, some 30px, a moment after the reader saw it -- a layout shift of
 * 0.14 on a page whose table is near the top (wiki page Dev Less, «글꼴»). So the server draws a row
 * in its place, of the same cells and inputs, which AhaWiki.Tablesorter.setUp takes away in the
 * same task as the widget puts its own in. Nothing is drawn between, and the two rows are as tall
 * as each other because the same rules draw them.
 *
 * Its inputs are read-only and out of the tab order: they are not the filter, which needs the
 * scripts. Where the page's scripts never set tables up -- the editor's preview -- wiki.less does
 * not show it; on paper no filter row is shown at all.
 */
object TablesorterMarkup {
  val placeholderClass = "filterRowPlaceholder"

  /** The row, for a table of this many columns; nothing for none. */
  def filterRowPlaceholder(columns: Int): String =
    if (columns <= 0) ""
    else Seq.fill(columns)("""<td><input type="search" class="tablesorter-filter" readonly tabindex="-1"></td>""")
      .mkString(s"""<tr class="tablesorter-filter-row $placeholderClass" aria-hidden="true">""", "", "</tr>")
}
