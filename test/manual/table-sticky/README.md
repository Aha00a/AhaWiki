# Sticky table headings harness

Draws sorted tables, three of them long, with the real stylesheets and
`AhaWiki.StickyHeadings.js`, under the navigation bar every page has, and measures where their
headings end up as the page scrolls:

- a `#!Table` that fits the page, and what `[[PageList]]` writes: no scroll box inside the page,
  the headings at the top of the screen right under the bar, the filter row under them and over
  their bottom edge, nothing drawn over the headings, and at the end of the table the bar on top;
- a `#!Table` wider than the page: it scrolls sideways, has no scroll box up and down, and its
  first column stays at the left. Its headings do not stay at the top -- with a sideways scroll
  box CSS cannot hold them to the page. And with the box scrolled to its far end, a link in its
  second column is asked whether it can be pressed and is found where it can be seen: that is a
  check of `test/manual/lib/floating-box.js`, which brought a link to the box's nearest edge,
  under the first column, until 2026-12-19 -- and `scripts/click-sweep.mjs` called two links of
  aha00a.com's PlayFramework dead for it. And a link split across two lines further apart than
  the box is wide -- the end of one line of a cell and the start of the next -- is asked where
  each piece can be seen: brought into sight as a whole, neither was (ahawiki.net's MacroInclude
  at a phone's width, 2026-12-19);
- a `#!Table` wider than the page whose first column holds a sentence to a row: at the page's
  width, where that column is under half the box the table scrolls in, it stays at the left with
  the corner cell over it; in a box 360px and 320px wide, where it is over half, it goes with the
  table, and a link in the second column can be pressed; and with its rows named in a few letters
  it stays in the 360px box too. The wide table above is asked the same in a 360px box: its rows
  are named in a few letters, but its column is as wide as its long heading;
- three short tables beside the contents box that floats at the right -- a `#!Table`, what
  `[[PageList]]` writes, and a `#!Query` with its count: each one's box ends where the contents
  begin, and every link of the contents is the thing on top where it is drawn.

Why it exists. From 2026-11-18 the box of a long table was held to 80% of the screen and scrolled
inside the page, so that the headings had a box to stick to; on 2026-12-17 the owner asked for the
scroll inside the scroll to go. Now the box drops its sideways scroll when the table fits, and the
headings stick to the page. Doing that showed a strip about 1.7px high between the headings and
the filter row through which the rows passing under could be read: the collapsed border between
two header rows is painted by neither. The filter row now sticks 2px into the row above.

That strip is a matter of paint, which a page cannot read back. The check stands for it by
position -- the filter row's top above the headings' bottom edge -- which is what the fix is.
Looking is the other half: scroll to the middle of the first table and zoom in on the headings.

The contents came a day later. A box that scrolls sideways stands beside a float; when the box of
a fitting table gave that scroll up it reached on under the contents, was drawn over them, and
took the clicks meant for their links -- with nothing to see, so it was the owner pressing a
contents entry on a page of tables that found it. The box is `display: flow-root` now, which
keeps it beside the float without a scroll. A `#!Query`'s block had always reached under the
contents -- it never scrolled -- and is the element `js.js` lets take a block's clicks; it got the
same rule the same day. The query here is written as the server writes one; until 2026-12-19 it
also carried the pointer-event styles `js.js` then set on a block, which the harness does not load.

The long first column came on 2027-01-02. A header cell's text is not wrapped at 40em as another
cell's is, so a first column of sentences is as wide as its longest -- and stayed at the left
however much of the box that was. On a phone it was most of it: 280px of a 360px screen on
ahawiki.net's Comparison of wiki software as first written, whose links `scripts/click-sweep.mjs
--phone --measure` told as lying under something, and on seven older tables of that site, one
of them with a first column as wide as its box. `AhaWiki.StickyHeadings.js` now measures the
column and marks a table whose column is over half its box (`wideHeaderColumn`), and
`.stickyHeaderColumn()` leaves such a table out. The check of the filter inputs a first column
lies over needs a column that stays over the middle of a phone's box, which no marked table has:
it takes the mark off first, which is how such a table is drawn where the script has not run.

The stacking check (the bar over the headings at a table's end) passes even with the box's
`isolation: isolate` taken out, because the table's own `backdrop-filter` makes a stacking context
too. `_mixins.less` says why the line is there anyway.

## Running it

`npm run harnesses table-sticky`, or serve the repository root (`python -m http.server 9998`) and
open <http://localhost:9998/test/manual/table-sticky/>. It ends in `PASS — N checks` or
`FAIL — n of N`. Nothing else is needed: no server, no login.

`--width=` on `scripts/harnesses.mjs` changes the window; Chrome makes none narrower than about
500px. For a phone's width, open it with `Emulation.setDeviceMetricsOverride` at 360 and 320.

## Trusting it

Before the change, with the stylesheets of `8912c675` (`git show 8912c675:app/assets/wiki.css`,
and `interpreter.css` the same) put in place of this checkout's, it says `FAIL — 9 of 13`: all
three boxes scroll inside the page, and the headings stick to the top of their box, two thousand
pixels above the screen. Put the files back with `git checkout` afterwards.

For the contents, the stylesheets of `7ef5ebf4` the same way: `FAIL — 5 of 23`. All four boxes
reach to the page's right edge, under the contents, and 33 of the 41 links are under one of them.

For the question, `ce385fdb`'s `test/manual/lib/floating-box.js`: `FAIL — 2 of 25`, the link in
the wide table's second column under the first column's paragraph, and the split link with nothing
at either piece; `a9026b8b`'s, `FAIL — 1 of 25`, the split link.

For the long first column, `f1e87d46`'s `public/js/AhaWiki.StickyHeadings.js`, which marks no
table: `FAIL — 5 of 34`. In the boxes as wide as a phone the first column of both wide tables
stays at the left, and the link in the second column is under it.
