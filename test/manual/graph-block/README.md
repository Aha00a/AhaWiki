# #!Graph block harness

Runs the real `public/js/AhaWiki.Graph.js` -- what draws a `#!Graph` block and `[[PageMap]]` --
over a graph as a page has it: the canvas and buttons `app/views/Wiki/_graphD3CanvasLayout.scala.html`
writes, and the data `app/views/Wiki/graph.scala.html` puts beside them, a
`<script type="application/json" class="wikiGraphData">` holding the page's name and the links.
Both are read from the templates, through `test/manual/lib/graph-layout.js`, which `graph-hud`
reads them by too.

It checks:

- `graph.scala.html` writes the data element and no script of its own;
- two graphs on one page, one whose id begins with a digit (most UUIDs do, and not every selector
  takes one) and one with a letter, each have every page of the links in them, and the page
  itself; each canvas is drawn on; each zoom button zooms its own graph;
- each graph is started once, and asking again starts nothing again;
- a graph put in after the page has loaded, with jQuery's `.html()` as the editor's preview does,
  is drawn when `initAll` is asked of it;
- nothing throws. One of the names holds a quote, a backslash and `</script>`.

Why it exists. Until 2026-12-19 the drawing was an inline script of four hundred lines written
into every page with each graph, the id, the name and the links filled in by Twirl, and nothing
could run it without a server. It was moved into a file at the owner's word, and this is where the
move is kept honest.

What it does not check: what the sliders do, the layout of the buttons (`graph-hud` measures
those), or a node pressed taking you to its page.

## Running it

`npm run harnesses graph-block`, or serve the repository root (`python -m http.server 9998`) and
open <http://localhost:9998/test/manual/graph-block/>. It ends in `PASS — N checks` or
`FAIL — n of N`. No server, no login.

## Trusting it

With `74d2b083`'s `graph.scala.html` (`git show 74d2b083:app/views/Wiki/graph.scala.html`), the
inline script, put in place of this checkout's, it says `FAIL — 1 of 1`: there is no data element
to draw from. Put the file back with `git checkout` afterwards.
