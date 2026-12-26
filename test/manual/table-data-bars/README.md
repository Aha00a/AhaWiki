# #!Table numeric columns and data bars harness

Draws the tables `InterpreterTable` writes, with the real tablesorter and its filter widget and
the real `less.css`, `wiki.css` and `interpreter.css`, without a server. It checks what was
argued from tablesorter's minified source when the numeric columns went in, by running it:

 * **Two header rows:** the `sorter-digit` on the header picks the parser, even when the first
   body cell is `₩1,200`, which tablesorter would otherwise read as text. That table holds a
   `-7%` because tablesorter's text sort is a natural sort: it puts `9` before `10` too, so
   without a negative the check passed with the wrong parser.
 * **Placeholders sort last**, ascending and descending. The empty `data-text` on `-`, `n/a`,
   `#N/A` and an empty cell is what does it.
 * **Spellings sort by value:** units, accounting parentheses and currency marks.
 * **The filter** finds `65,4` in `65,438,723` and does not find `n/a`. That is the price of the
   empty `data-text`, and why number cells do not carry one.
 * **The look that can be measured:** numeric headers and cells right-aligned, an axis line only
   in the column with both signs, a bar in each barred cell and none in a column of zeros.
 * **`heat=`:** the colour's opacity follows `--heat` on every row -- the even rows' background
   does not cover it -- none on a placeholder, a bar and a colour in one cell, and the text on the
   strongest cell at 4.5:1 or better in the theme drawn.
 * **`tag=`:** a chip as wide as its word, the four tones and two worked-out hues in six colours,
   no chip on a placeholder, and the text at 4.5:1 or better on every chip in the theme drawn.
 * **`compact`:** closer cells, type at 0.92, a thinner bar inset -- while the header keeps its
   room for the sort arrow and the filter row its own padding. Those two are what setting the
   padding with a selector instead of `--table-cell-padding` would take away.

 * **A `#!Query` table sorted by the server:** the column it names (`data-sorted-column`,
   `data-sorted-order`) is marked downwards by `AhaWiki.Tablesorter.markServerSort` without the
   rows moving, the other headings show both arrows, faint, and the first click on the marked
   one turns the order round. Until 2026-12-20 no column was marked, and the mark of a column not
   sorted was the downward arrow alone, so every heading read as sorted downwards. `?unescaped`
   leaves the script out, and these fail with it.

 * **A `#!Query` table with groups** (`InterpreterQuery.renderTable`) keeps them. Each group's rows
   are a tbody of their own under its heading in another, which tablesorter leaves where it is: a
   click on a column's heading sorts inside each group, also by a rating set since the table was
   set up, and a filter that leaves a group no row takes its heading out of sight. Until 2026-12-26
   headings and rows were one tbody, and the first click put the headings among the rows, or all
   of them at the bottom. `?onebody` draws it so again, and five of its checks fail.
   This table comes sorted upwards, which the one above does not, and its first check with a click
   found a second fault that day: the first click on a column marked upwards sorted it upwards
   again, and nothing was seen to happen.

 * **A drop-down whose choices the table gives itself** keeps them. A map's table is set up with
   `filter_functions` -- `>=9` for ratings, `<=100` for distances, and since 2026-12-22 a
   `#!Query` map's values one by one (`InterpreterQuery`, `view map`) -- and the drop-down source
   `AhaWiki.Tablesorter.js` sets for escaping took those over from 2026-12-01: the rating filter
   listed the ratings, and a cell of two values was one choice. The table here is set up the way
   a map's is; with the file as it was before 2026-12-22 its four checks fail.
   Since 2026-12-23 it also has a column of opening hours, as a `#!Query` map draws `openingHours`
   (`logics.wikis.OpeningHours`): its drop-down offers the days of the week in the week's order --
   its heading says `filter-select-nosort`, or tablesorter would sort them as text -- and a day
   keeps the rows whose cell's `data-days` hold it. The filters are the ones a map's table has,
   from `public/js/AhaWiki.Map.js` since 2026-12-26; until then this page had a copy of them.

 * **Opening hours in a narrow column** keep their days and each hours whole, the comma with the
   hours before it: a cell 90px wide breaks only between them (`.openingHoursPart`, `wiki.less`).
   The day the hours were first drawn, a map's table at a desktop's width had `17:00–` above
   `24:00`, and a comma between two parts stood on a line of its own. Without the rule each part
   breaks onto two to four lines; the last check makes sure the box is narrow enough to show that.

 * **Setting the tables up moves none of their cells.** Each table carries the row the server
   draws in the filter row's place (`logics.wikis.TablesorterMarkup`), and
   `AhaWiki.Tablesorter.setUp` -- what a page calls -- takes it away as the widget puts its own in;
   and a heading has the sort arrows' room before it has the arrows (`_wiki_table.less`). So every
   cell is where it was and as large, and each table has one filter row. Until 2026-12-21 the row
   came after the page had been drawn and pushed what was under a table down by it, 28px a table
   here; until 2026-12-27 the arrows' room did, 18px a column, and in a phone's width rows of two
   lines became one. `?noplaceholder` takes the server's row away first, and `?lateroom` the
   arrows' room, to see that check fail. Run it at a phone's width too:
   `node scripts/harnesses.mjs table-data-bars --width=360`.

That every number spelling reads to tablesorter as the value the server gives it is
`test/table.number-contract.test.mjs`, under `npm test`; this page is for what needs a browser.

The tables are the markup `InterpreterBlockUnit` asserts, with more rows. When
`InterpreterTable` changes what it writes, change them here too. Nothing checks that they match.

The result is printed on the page as `PASS`/`FAIL` lines.

## Running it

The Browser pane refuses `file://`, so serve the repository root:

```bash
python -m http.server 9998
```

and open `http://localhost:9998/test/manual/table-data-bars/`. `.claude/launch.json` has this
as `static`. `?theme=dark` draws the dark theme; nothing is stored.

`?onebody` draws the table with groups as it was until 2026-12-26 (above).

`?strip` takes `sorter-digit` off the headers and `data-text` off the placeholders before
tablesorter starts. The parser, sort, placeholder and filter checks then fail, which shows they
test something. The look checks do not depend on either, and keep passing.

Look at the `bar=all` and `heat=` tables in both themes, not only at the result. The checks do not see
whether a bar is too faint, or whether the axis line is visible against it.
