# Graph widening harness

Draws the Adjacent Pages graph of a small made-up wiki with the real
`AhaWiki.AdjacentPagesGraph.js` and d3, answering `/api/links` itself, and counts what came into
the graph. The counts are the ones its Metrics panel shows.

The graph starts at one page and follows links, nearest first, until it holds 500 pages. A page
with more than 100 neighbours is drawn, with its lines to the pages that are there, and the graph
does not go on through it: that two pages share a language or a country does not relate them, and
one such page used to fill the graph. The page whose graph it is brings all of its neighbours,
however many. Why 100, and what else was weighed, is on the wiki page MacroAdjacentPages.

What is checked: 101 neighbours stop the widening and 100 do not; neighbours are counted, not
links; a line between such a page and one already drawn is there; nothing beyond it is asked for;
and the graph of a page of many still holds all of them.

## Running it

`npm run harnesses graph-widening`, or serve the repository root (`python -m http.server 9998`)
and open <http://localhost:9998/test/manual/graph-widening/>. It prints everything at once when it
is done, and ends in `PASS — N checks` or `FAIL — n of N`.

## Trusting it

`?graph=` loads another copy of the script. With the one from before the change --
`git show 2b7671d8:public/js/AhaWiki.AdjacentPagesGraph.js` written next to this file as `_old.js`,
then `node scripts/harnesses.mjs "graph-widening?graph=_old.js"` -- it says `FAIL — 3 of 4`: the
graph holds 412 pages where it ought to hold 164. The fourth check, a page of many as the root,
passes there too; it is the one that says the change did not go too far. Delete `_old.js`
afterwards.

The graphs are drawn and `/api/links` is answered by `../lib/adjacent-graph.js`, which
[graph-rest](../graph-rest/) and [graph-hud](../graph-hud/) use too. Each answer is a copy of the
links, as one read from JSON is. The script marks the links it is given, and with the same objects
handed to both graphs the second one came out empty.
