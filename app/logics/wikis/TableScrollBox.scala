package logics.wikis

/**
 * The box a `wikiTableSimple` table scrolls sideways in when it is wider than the page
 * (`_wiki_table.less`), written by the server around every table the engine writes.
 *
 * Until 2026-12-27 `js.js` put it around them once the page had been drawn. The box stands beside
 * the contents floating at the right, and a table as wide as the page does not: a
 * `#!WikiSyntaxPreview` was drawn under the contents and then jumped up beside them, 21 to 348px
 * on 14 pages of ahawiki.net (wiki page Dev Page, «글은 스크립트를 기다리지 않는다»).
 *
 * Not around a `#!Table`: the block it is in is its box. The templates under `app/views` write the
 * same `div` themselves.
 */
object TableScrollBox {
  def apply(table: String): String = s"""<div class="wikiTableSimpleScroll">$table</div>"""
}
