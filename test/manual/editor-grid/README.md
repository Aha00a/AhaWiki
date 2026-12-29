# Editor grid harness

Opens the real editor scripts on a `#!Table` block and then a `#!gantt` block whose cells hold
quotes, edits one other cell, and checks that every cell was shown whole and written back as it
was.

It exists because both grids built each `<input value="...">` with jQuery's `.text().html()`,
which escapes `<`, `>` and `&` but not `"`. A cell holding `27" monitor` showed as `27`, a cell
starting with a quote (`["Name: X"]`, a quoted csv field, a Gantt task `"Phase 1" kickoff`) showed
as nothing, and the next edit of any cell wrote those losses into the page -- silently, on the
block a section's Edit link opens straight into the grid. Fixed on 2026-11-21 with an escaper of
the editor's own; since 2026-12-01 it is the one every page script uses, `escapeHtml` in
`public/js/AhaWiki.DomUtil.js`, which this page loads before the editor's scripts as a page does.
With the old script this page prints five FAILs, with the text each cell came out as.

Then it moves rows of a `#!gantt` grid, with Alt and an arrow and by their numbers with the mouse, one
and two together, up, down, to the end and onto themselves, and reads the order, which rows are
picked, the row the cursor is on and the text written; and takes one move back. The two ways had
their own copy of how a row goes past another until 2026-12-27, when they became one function
(`putGanttRowsAfter` of `Wiki/edit.page.js`); these checks were written first, against the two.

Then it opens a section, a `#!Table` block and a `#!gantt` block each as its Edit link does, in an
edit screen of its own (`../lib/edit-screen.html`, which has the stylesheets and reads the line over
a partial edit from the template), and looks at the link in that line, which goes between the text
and a grid: none over a section, the link to the grid over a block, the link back over a grid, and
a press goes where the link says. Written into a block or out of one, the text gains the link or
loses it. From 2026-05-11, the day the link came, to 2026-12-29 the template wrote «Switch to Table
Editor» over every section opened by its heading's Edit link, where a press did nothing. With the
script and the template of before, three FAILs.

And, since 2026-12-30, a table block with text after it, which is edited as text, in a section and
in a whole page; one with only empty lines after it, which opens in the grid and keeps its closing
line and those lines when a cell is edited; and the screen of a whole page that is a table block or
a gantt block, which has one button between the grid and the text, and none over plain text. Until
that day a text that began with a table block opened in the grid whatever followed, the closing line
and the rest as rows, which the next edit of a cell wrote back as rows; and a whole page had no way
from the table's grid to its text. With the script of the day before, eight FAILs.

And the same day, that button and the link of a block in a screen 360px and 320px wide: in the
screen, on one line, the page no wider than the screen, the link pressed, the button taking a press
11px above and below its middle. With the button's padding taken away, which leaves it 16px high,
four FAILs. The first run failed for the edit screen's sake and not the button's: its grids were laid
out without the body the template scrolls a wide grid in, and the page came out 460px wide.

## Running it

```bash
python -m http.server 9998
```

from the repository root, then open
<http://localhost:9998/test/manual/editor-grid/>. It runs by itself and ends in `PASS` or `FAIL`.
Same shape as `../editor-keys/`: the same vendored files, no server, no login.

Two things on the page are not failures: an alert that the attachment list could not be read, and
an exception from the Wikipedia helper. The edit page asks the server for the first and loads the
second from a script this page does not include; neither touches the grids. Driven headless, accept
the alert or the page stops there.
