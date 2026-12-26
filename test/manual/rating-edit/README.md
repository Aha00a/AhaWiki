# Rating edit harness

Presses the ratings of a `#!Query` list and of a page's own Rating block with the real
`AhaWiki.Rating.js`, `wiki.css`, `interpreter.css` and tablesorter, without a server or a login, and checks what
setting a rating from where it is shown is for:

 * **How it stands**: drawn as the number it holds; with no rating an empty button whose `+` is the
   stylesheet's, so the column still sorts it as a page with no value; in a table the whole cell is
   what is pressed; a page the reader may not edit has its number and nothing to press.
 * **Enter** sends what was typed, for that row's page, with the tokens a save carries; the button
   then shows the rating as the server wrote it (`9` becomes `9.0`) and has the cursor. No other
   row's field opens, with Shift held or without. A rating left as it is sends nothing.
 * **Leaving the field** saves; **Escape** leaves the rating as it was; **an emptied field** takes it out.
 * **− and + at the field's sides** change what it holds by a tenth of a point (half a point until
   2026-12-22), counted in tenths -- from 7.3 to 7.4, where 7.3 / 0.1 floored had stayed on 7.3 --
   to the nearest step that
   way, between 0 and 10, and from nothing give 7.0. A press keeps the field open with the cursor in
   it, sends nothing, and takes a refusal's message away. They go when the field does.
 * **A 409** — the page saved by someone else in between — is answered by asking again.
 * **A refusal** leaves the field open with what was typed and the reason under it: the server's own
   words for a value that is not a rating.
 * **The table** keeps its rows where they are while ratings are set, and sorts by the new ones afterwards.
 * **The page's own rating** reloads the page; one set from a list does not.
 * **On a phone**, in a box as wide as a 320px phone leaves a page's text: a film's name is on two
   lines at the most, its rating is in view beside it before the table is scrolled, the rest is a
   scroll sideways away in the table's own box -- and a pressed rating's field is in view with its
   − and its +, the box having scrolled to it.
 * **A cell of several values**, in a frame 320px wide, since its rule asks about the window: five
   makers' names are five lines at the most, a column of one maker to a row stays as narrow as it
   was, and in the page's own wide window such a cell has no floor.
 * **A column that says what each row is** (`show class`), in the same frame: a class is named with
   its mark before it, and the mark stays on the name's line in a column squeezed to its longest
   name; after the rating, the column leaves the rating in view and begins in view itself.
 * **In a `#!Query` map's table** (`view map`) a rating stands on its dot's line, after the dot, and
   so does its field with its − and +, in a column squeezed as narrow as a phone's; Escape puts it
   back there.

The phone came on 2026-12-19. A table is laid out as narrow as its words allow before its box
scrolls, and a name's words are short: the name column was as wide as its heading, 89px, with a
film's name on three and four lines. It has a floor of 8em now (`wiki.less`). With the stylesheet
of `0a271a9e` in place of this checkout's the page says `FAIL — 1 of 38`, the names on 4 and 3
lines; with that commit's `AhaWiki.Rating.js` and this stylesheet, 1 of 38 again, the field's +
past the box's edge.

The cell of several values came the same day: with the stylesheet before it, `e75ba43a`'s, the
page says `FAIL — 1 of 42`, the five names on 17 lines in a column 79px wide. Which cell holds
several values the server says (`InterpreterQuery`, class `several`), and `RatingSpec` pins that;
the frame's markup is a copy, as the rest is.

The map's rating came on 2026-12-22. In a table the button is a block the cell's width, to be
pressed anywhere in the cell; the map's cell begins with the dot of the rating's colour, and the
block put the number on the line under it. With `interpreter.css` as it was before the cell got
its class (`td.ratingCell`, now in `_map.less`) the page says `FAIL — 3 of 46`, the dot at 761px
and the number at 778px.

The class column came on 2026-12-25, with `show class`. A link to a class has the class's mark
before its name (`a.schema-link::before`, `wiki.less`), and a wiki page's words give way anywhere
when a table is squeezed, so the column was 64px wide with a class's name on four lines. Each
link is kept whole now (`td.queryClass a`, `wiki.less`): with `wiki.css` without that rule the
page says `FAIL — 1 of 49`, the three names on 4, 2 and 3 lines. The column is after the rating
in the frame's table. Before it, measured here, the rating ended at 333px in a box 320px wide --
out of view until the table was scrolled -- and a table whose author wants both in view on a phone
puts them in this order.

The server is answered here by a few lines that stand in for `Wiki.rating`: `Locked` may not be
edited, `Busy` is in conflict twice, everything else is rated as the server would. What the server
really does is `RatingSpec`'s and `PageRatingSpec`'s.

The markup is what `InterpreterQuery`, `InterpreterSchema` and `Wiki/map.scala.html` write for a reader who may edit,
copied in. `RatingSpec` pins what they write; nothing checks that this copy matches it, so change
both together.

That note was not enough once. The rating's heading became a star on 2026-12-19, and the four
tables a `#!Query` draws here went on writing the word `ratingValue` until 2026-12-25: every check
passed, on a rating column wider than a reader's -- the phone's table was 556px wide here and is
489px. `test/harness.query-heading.test.mjs` reads the heading out of `InterpreterQuery.scala` now
and asks every harness's copies for it. The map's table keeps the word, as its template writes it.

Not copied, and not this page's to check: what a table is set up by -- the mark of the column it
comes sorted by, and the row the server draws in the filter row's place. This page sets its tables
up itself. Those are `test/manual/table-data-bars/`'s.

It exists because the first stylesheet showed the button and its field together: in a table the
button is `display: block` to fill its cell, and that outranks the browser's own rule for `hidden`.

A press is made by the page here, as a `mousedown` and a click. That a real tap leaves the cursor
in the field -- leaving it would save and close it -- was seen with real ones, a finger's and a
mouse's, sent through the DevTools protocol (`Input.dispatchTouchEvent`,
`Input.dispatchMouseEvent`). Send them again after a change to how the buttons are pressed.

The result is printed on the page as `PASS`/`FAIL` lines. `?theme=dark` draws it in the dark theme.

## Running it

`npm run harnesses -- rating-edit` opens it in headless Chrome and says whether it passed. To look
at it, serve the repository root (the Browser pane refuses `file://`):

```bash
python -m http.server 9998
```

and open `http://localhost:9998/test/manual/rating-edit/`.
