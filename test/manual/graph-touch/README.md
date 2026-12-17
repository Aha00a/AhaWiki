# Graph touch harness

Draws the Adjacent Pages graph of five made-up pages with the real `AhaWiki.AdjacentPagesGraph.js`,
`AhaWiki.D3CanvasControls.js` and `adjacent.css`, stops its layout, and then moves and zooms it: with
one finger, with two, with the two zoom buttons, and with Ctrl and the wheel. What came of each is
read off the canvas -- where the five pages are drawn before and after -- and not asked of the script.

What is checked:

 * **One finger is the page's.** The graph stands, and the script leaves every move to the browser.
 * **Two are the graph's.** Spread, closed or moved together, what was between them stays between
   them, and the browser gets none of it. When one of the two is lifted first, as it always is, the
   graph neither jumps nor lets the page scroll under the other.
 * **A page that is scrolling goes on scrolling**, and the graph does not move as well, when a second
   finger comes down.
 * **It stops** at its nearest and its farthest, and comes back from there at once.
 * **The buttons** zoom around the middle of the graph, and one undoes the other.
 * **The wheel** alone is the page's; with Ctrl it zooms around the pointer.
 * **In fullscreen** one finger moves the graph.
 * **The canvas has the screen's dots**, up to two to the px, and what is drawn on it stays where it was
   and as large as it was. The page says how many dots its screen has.
 * **A canvas that is as large as it should be is left alone**, in a graph 340.4px wide as well. One
   that is given its size again is made anew.
 * **A graph that changes its size**, as on a phone turned on its side, is drawn again by itself, with
   its middle in the middle.

Why it is one finger for the page and two for the graph is on the wiki page MacroAdjacentPages,
«움직이고 확대하기», and why two dots and not three, under «화면 해상도에 맞춰 그리기».
`#!Graph` and `[[PageMap]]` have all of this from the same function, `createView`
of `AhaWiki.D3CanvasControls.js`. Their script is written into their page by `graph.scala.html` and
cannot be loaded from a file, so they are not drawn here.

## What it cannot see

The touches are made by the page itself, and the browser does nothing with such a touch: it does not
scroll, and it does not decide which moves to send. So two halves of this are only asked about -- that
the stylesheet tells the browser who has which finger (`touch-action`), and that the script keeps from
the browser each move the graph follows. The second was learned from a real touch. Until the script
kept them, a graph in fullscreen went a fifth of the way its finger went, because Chrome sent only
some of the moves; with the touches made here it followed exactly.

Nor does it see whether a graph looks sharp, or what the dots cost. Take a picture at a
`deviceScaleFactor` of 3, and count the pictures a second while two fingers move.

After a change to how fingers are handled, send real ones: `Input.dispatchTouchEvent` of the DevTools
protocol, with `Emulation.setTouchEmulationEnabled`, through `scripts/lib/headless-chrome.mjs`.
Headless Chrome grants no page fullscreen, so for that the wrapper has to be laid over the window and
`document.fullscreenElement` replaced, as this page does.

## Running it

`npm run harnesses graph-touch`, or serve the repository root (`python -m http.server 9998`) and open
<http://localhost:9998/test/manual/graph-touch/>. It takes a second or two and ends in
`PASS — N checks` or `FAIL — n of N`.

## Trusting it

`?controls=` and `?graph=` load another copy of a script. With the ones from before the change:

```bash
for f in AhaWiki.D3CanvasControls.js AhaWiki.AdjacentPagesGraph.js; do
  git show 79f6212f:public/js/$f > test/manual/graph-touch/_old.$f
done
node scripts/harnesses.mjs "graph-touch?controls=_old.AhaWiki.D3CanvasControls.js&graph=_old.AhaWiki.AdjacentPagesGraph.js"
```

it says `FAIL — 16 of 28`: everything two fingers do, the zoom button, one finger in fullscreen, and
all that has to do with the canvas. With the ones of `ca583e14`, which has the fingers and draws one
dot to the px, it says `FAIL — 9 of 28`. Delete both files afterwards.
