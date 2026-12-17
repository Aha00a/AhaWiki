# Graph rest harness

Draws the Adjacent Pages graph of a small made-up wiki of films with the real
`AhaWiki.AdjacentPagesGraph.js`, `AhaWiki.D3CanvasControls.js`, `AhaWiki.GraphGlow.js` and d3,
answering `/api/links` itself, and counts what the graph does from outside: the ticks of its
layout, how often its canvas is drawn, what it asks for, and where its posters are drawn.

What is checked, in order:

 * **It fills.** The first 500 pages are in the graph within 22 seconds, with no more than three
   questions out at once, and it does not ask far past the 500.
 * **It rests.** Once the last link is in, the layout cools and stops. The glow under the nodes
   still breathes, and each breath is the whole graph drawn again, so that is some ten pictures a
   second and not thirty.
 * **No poster lies on another.** The sizes are read off the canvas, as drawn.
 * **More** widens a graph that was at rest. **Stop** stops it.
 * **Out of sight it stands still**: no layout, no pictures, no questions. It goes on when it is
   scrolled back, and one that was stopped stays stopped.

Why each is as it is, and what was measured on live pages, is on the wiki page MacroAdjacentPages;
the glow's part is on Dev GraphGlow. `#!Graph` and `[[PageMap]]` come to rest by the same
function of `AhaWiki.D3CanvasControls.js`, and do not wait out of sight. Their script is written
into their page by `graph.scala.html` and cannot be loaded from a file, so they are not drawn here.

## Running it

`npm run harnesses graph-rest`, or serve the repository root (`python -m http.server 9998`) and
open <http://localhost:9998/test/manual/graph-rest/>. It scrolls the page itself; leave it alone
until it is done, which takes about a minute. It prints everything at once and ends in
`PASS — N checks` or `FAIL — n of N`.

## Trusting it

`?graph=` and `?glow=` load another copy of a script. With the ones from before the change:

```bash
git show 40f29587:public/js/AhaWiki.AdjacentPagesGraph.js > test/manual/graph-rest/_old.js
git show 40f29587:public/js/AhaWiki.GraphGlow.js > test/manual/graph-rest/_oldGlow.js
node scripts/harnesses.mjs --lines "graph-rest?graph=_old.js&glow=_oldGlow.js"
```

it says `FAIL — 6 of 12`: 27 seconds to fill, still moving after 15 more, thirty pictures a second,
43 of 80 posters with another on their middle, 240 pairs touching, and thirty ticks a second while
scrolled away. Delete both files afterwards.

Half of the films have no pages of their own, and they are what makes the posters a check. With
fourteen pages around every film the old script passed it: the films pushed each other apart.
