# Blocks under the floating contents harness

Draws a `#!Kanban` board and a `#!Slide` deck, each after a contents box that floats at the right
as `[[TableOfContents]]` writes one, with the real stylesheets, and checks for each:

- it begins below the contents, not beside them;
- it is still as wide as the page;
- every link of the contents is the thing on top where it is drawn.

And a block of two paragraphs, as `#!Markdown` writes schema.org's description on a term's page,
with the real `js.js`:

- a link in the second paragraph is on top where it is drawn;
- each paragraph stops where the contents begin, and no entry of the contents is under one;
- the block's Edit button is off the contents, at the top of what it edits.

And, since the boxes that float were lifted over the blocks:

- an author's `#!Html` box, which no rule keeps off the contents and which does lie under them:
  every entry of the contents is on top all the same, and the box's own link can be pressed;
- a `#!Schema` box, which floats inside its own block: the block's Edit button is on the box's
  corner, on top;
- the bar at the top of the window: contents scrolled under it are under it.

Why it exists. A board and a deck are as wide as the page and what they draw does not flow round
a float, so they began where the page's text had got to and lay under the contents. A board's
third list was behind the contents box, which could be seen; that every contents link at the
board's height took no click could not. `js.js` makes a block's wrapper pass pointer events
through and lets the block's first element take them, and for a board that element is the whole
board. It was found on 2026-12-18 by asking every page of ahawiki.net which links of a floating
box were under something: about 40 on three pages for boards, 5 on one for a deck. A table's box and a
`#!Query`'s block had the same fault and stand beside the contents now
(`test/manual/table-sticky/`); a board and a deck go below them, as a graph does, because narrowed
they would show less.

The block of paragraphs came a day later. `js.js` makes a block's wrapper and its content pass
pointer events through and gave them back to the block's first element alone, so in a block of
several nothing after the first could be pressed. The terms a description names had just become
links, and most were in a second paragraph. Every element takes them back now, and each paragraph
is `display: flow-root`, so that it stops at the contents instead of taking their clicks.

Then the boxes themselves were lifted (`z-index: 1`), which ends it for every kind of block:
until then each kind that could lie under the contents had needed a rule of its own, and one
nobody had thought of -- the `#!Html` box here -- took the contents' clicks. Lifting them alone
breaks two things, which the last two checks are for: the bar at the top is z-index 1 too, so the
article has to be a stacking context of its own or the contents pass over the bar; and a Schema
box lifted over its own block's Edit button hides it, so the button is lifted as well.

The last block is one whose first element a script replaces once the page has loaded -- what the
script of an embedded tweet does to the tweet's `<blockquote>`. `js.js` gave pointer events back
to the elements a block had at load and placed the block's Edit button by the first of them, so
until 2026-12-19 nothing in the tweet could be pressed and the button went to the top left corner
of the window, under the bar: an element no longer in the page measures as an empty box there.
The two checks: a link in what the script put in can be pressed, and the button is on it.

The board and the deck carried, until 2026-12-19, the three pointer-event styles `js.js` then set
on a block, written into the markup from before the harness loaded that script. `js.js` sets none
now, and the markup has none. Each has contents of its own -- once the first block is
below its contents, a second one after it would be below them whatever its own rule said.

`test/manual/lib/floating-box.js` is the question itself, which link is under something, shared
with `table-sticky` -- and with `scripts/click-sweep.mjs`, which asks it of every page of a site.

## Running it

`npm run harnesses contents-float`, or serve the repository root (`python -m http.server 9998`)
and open <http://localhost:9998/test/manual/contents-float/>. It ends in `PASS — N checks` or
`FAIL — n of N`. Nothing else is needed: no server, no login.

On a phone the contents do not float, and there is nothing for this to check.

## Trusting it

With the stylesheets of `12a61831` (`git show 12a61831:app/assets/wiki.css`) put in place of this
checkout's, it says `FAIL — 4 of 8`: the board begins 320px above its contents' bottom with 12 of
their 15 links under it, and the deck 305px above with 11. Put the file back with `git checkout`
afterwards.

For the paragraphs, each half alone: `2a2d5b75`'s stylesheet with this `js.js` says
`FAIL — 3 of 14` (the paragraphs run under the contents, an entry is under one, the Edit button is
on the contents), and this stylesheet with `2a2d5b75`'s `js.js`, `FAIL — 1 of 14` (the link in the
second paragraph).

For the lifting: with `1b5038bf`'s stylesheet the page says `FAIL — 1 of 21`, four entries of the
contents under the `#!Html` box. With the boxes lifted and nothing else, `FAIL — 2 of 21`: the
Schema box over its block's button, and the contents over the bar.
