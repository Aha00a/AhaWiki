# Graph touch harness

Draws the Adjacent Pages graph of five made-up pages with the real `AhaWiki.AdjacentPagesGraph.js`,
`AhaWiki.D3CanvasControls.js` and `adjacent.css`, stops its layout, and then moves and zooms it: with
one finger, with two, with the two zoom buttons, and with Ctrl and the wheel. A second graph, of six
pages, is moved with the mouse. What came of each is read off the canvas -- where the pages are drawn
before and after, through `test/manual/lib/graph-pages.js` -- and not asked of the script.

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
 * **Without fullscreen**, as an iPhone's browser is for anything but a video, the button is still
   there and fills the window with the graph instead (since 2026-12-21; until then it was taken away):
   pressed, the graph is the window's size and the page is put away under it, one finger is the
   graph's, and pressed again it is back in the page. A third graph is drawn for it with
   `Element.prototype.requestFullscreen` taken out. The graph script from before
   (`git show 0a53dba4:public/js/AhaWiki.AdjacentPagesGraph.js`) says `FAIL — 1 of 35`. What it does
   not see is the rest of a real page: there, until the article was lifted over it, the footer and
   the button back to the top were drawn over the filled graph -- seen by pressing the button on
   ahawiki.net's AhaWiki in a 390px phone with the fullscreen API taken away.
 * **The canvas has the screen's dots**, up to two to the px, and what is drawn on it stays where it was
   and as large as it was. The page says how many dots its screen has.
 * **A canvas that is as large as it should be is left alone**, in a graph 340.4px wide as well. One
   that is given its size again is made anew.
 * **A graph that changes its size**, as on a phone turned on its side, is drawn again by itself, with
   its middle in the middle.
 * **The names are in the typeface of the text around the graph**, though that is a web font that
   comes after the page has been drawn. A canvas is out of a stylesheet's reach, and until 2026-12-27
   the names here and in a `#!Graph` were in the device's `sans-serif`, on a page in Pretendard. A
   `[[PageMap]]` had asked for the text's typeface, and had it but for the syllables whose slice was
   late: 15 of its 57 Korean names changed typeface in the middle. `writesInLateFont` of
   `test/manual/lib/graph-pages.js` gives the text a font for the time of the check, and
   `graph-block` and `page-map` ask it too. How the font is given: wiki page Dev Less, «글꼴».
 * **The mouse**, on the second graph. The ground dragged moves the whole graph. A click on a page asks
   for nothing and goes nowhere, since the graphs here do not link to pages. A page dragged is drawn
   where it is let go, and asked for its links, which widens the graph from there. A page dragged off
   the graph and back goes on with the mouse until it is let go. Three of its pages are asked for and
   never answered, and three are as many as a graph waits on, so the other two are never asked for
   until the mouse lets one go.

Why it is one finger for the page and two for the graph is on the wiki page MacroAdjacentPages,
«움직이고 확대하기», and why two dots and not three, under «화면 해상도에 맞춰 그리기».
`#!Graph` and `[[PageMap]]` have all of this from the same functions, `createView` and `bindMouse`
of `AhaWiki.D3CanvasControls.js`. They are not drawn here; their scripts, `AhaWiki.Graph.js` and
`AhaWiki.PageMap.js`, are run by `test/manual/graph-block/` and `test/manual/page-map/`, which press
them with the mouse and do not touch them.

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

it says `FAIL — 17 of 34`: everything two fingers do, the zoom button, one finger in fullscreen, all
that has to do with the canvas, and the page let go after a drag, which is not asked for its links.
With the ones of `ca583e14`, which has the fingers and draws one dot to the px, it says
`FAIL — 10 of 34`. With the ones of `e9578d71`, from before the two graphs shared their mouse, it
says `FAIL — 1 of 34`: that same page let go. The mouse of then looked for a page where it was let
go, before the layout had drawn it there, and a page let go within a frame of its last move was not
found. Delete the files afterwards. The counts are of the harness as it was on the day of each; it has
grown since, and every one of these fails the check of the typeface as well.
