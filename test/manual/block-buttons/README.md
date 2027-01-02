# Block buttons harness

Puts a page's blocks in front of the real `public/js/js.js` and checks the Edit and Copy buttons it
gives them: each can be pressed, none lies on another, and a block that draws nothing shows none.

The page is a «Wiki Text | Result» table written the way pages brought over from Trac write it, its
HTML split across `#!html` blocks with the markup as code and the drawn table in between. The
markup is copied from what the server sends for aha00a.com's `AhaTracTable`. Two things about it
are the browser's, not the engine's, and the harness checks first that they hold:

- The first block leaves its `<table>` and `<td>` open, so every block after it is put inside that
  cell, and inside the first block.
- A block that only closes one cell and opens the next (`</td><td>`) is left holding nothing: its
  `</td>` closes its own two `div`s as well.

Until 2026-12-19 `js.js` made two mistakes there. It gave the first block a Copy button for the
code after it, which is a block of its own with its own Copy -- and the second Copy lay on that
code's Edit. And it gave the block that holds nothing an Edit button at the top of the nothing it
draws, which is where the next block's Edit is: one button on the other, the one underneath editing
other lines than the one shown. `scripts/click-sweep.mjs` found both on the first run over all of
aha00a.com.

## A table that leaves the button no room

Since 2027-01-02 the page also draws two tables of ahawiki.net's «Comparison of Wiki Software», a
product to a column, in frames 1,400px, 1,100px, 360px and 320px wide, and a small table beside
them. A block's Edit button goes beside the block when there is room there and into the block's top
right corner when there is not, which in a table as wide as the page is its last heading: «Edit» lay
on «나무위키», the twelfth product. It is now its icon alone, in the room that heading keeps for its
sort arrows. The harness asks of each table that the button lies on no heading's words, can be
pressed and is at the height of the headings, and of the small one that the button is still beside
it, whole. Why that place and not another: wiki page Dev Editor, «블록 단추와 휴대폰».

Where js.js puts a block's buttons is checked in two more places, each with the page it needs:
`test/manual/slide-layout/` (a `keynote` deck, whose block begins with a `<link>`) and
`test/manual/contents-float/` (an embedded post, whose first element a script replaces).

## Running it

`npm run harnesses block-buttons`, or serve the repository root (`python -m http.server 9998`)
and open <http://localhost:9998/test/manual/block-buttons/>. It ends in `PASS — N checks` or
`FAIL — n of N`. No server, no login.

## Trusting it

With `ce385fdb`'s `js.js` (`git show ce385fdb:public/js/js.js`) put in place of this checkout's, it
fails five of its first ten checks: the first block has a Copy button, the code's Edit is under it, the two
blocks that draw nothing show an Edit each, and two buttons lie on others. Put the file back with
`git checkout` afterwards.

With `bdde6e2c`'s `js.js` it says `FAIL — 8 of 48`: the button is on «나무위키» in both
tables at every width, the phones' too, where it was its icon already and stood 2px to 4px into the name.
