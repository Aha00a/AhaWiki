# #!Graph block harness

Runs the real `public/js/AhaWiki.Graph.js` -- what draws a `#!Graph` block --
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
- the mouse, on the first two graphs with their layouts stopped, through `test/manual/lib/graph-pages.js`:
  the ground dragged moves the whole graph; a page dragged is drawn where it is let go, and is no
  click; a page dragged off the graph and back goes on with the mouse until it is let go; a drag
  whose let go the page did not hear, as over a menu, ends where the mouse was last seen with the
  button down; a click on a page goes to it in the graph that links to pages and nowhere in the one
  that does not, and a page dragged goes nowhere in either. Where a click goes is read through the
  Navigation API, which keeps the harness from going there;
- the «Min degree» slider of Control, moved to 2, to 3 and back to 0: the pages left are the page
  itself and those with that many neighbours, with the links between them, and at 0 all of them again;
- every name begins beside its page's dot. The page's own dot is twice as large as the others, and until
  2026-12-27 its name began under it;
- the names are in the typeface of the text around the graph, though that is a web font that comes
  after the page has been drawn (`graph-touch` tells why);
- nothing throws. One of the names holds a quote, a backslash and `</script>`.

Why it exists. Until 2026-12-19 the drawing was an inline script of four hundred lines written
into every page with each graph, the id, the name and the links filled in by Twirl, and nothing
could run it without a server. It was moved into a file at the owner's word, and this is where the
move is kept honest.

Until 2026-12-27 it did not touch the sliders, and said so here. That day two graphs' copies of the
same list of pages were made one, and the first look at what the sliders do found that «Min degree»
had taken every link off a `#!Graph` since the day it came, 2026-04-29, and that 0 did not bring
them back: d3 puts the pages themselves in place of the names a link is given, and the filter went on
comparing names. On <https://ahawiki.net/w/예시%20지식%20지도> 16 links became 0.

What it does not check: what the other sliders do, or the layout of the buttons (`graph-hud` measures
those). Nor what the browser itself does with a mouse: the one here is made by the page, and with
such a mouse the browser selects no text and moves no focus. A real one (`Input.dispatchMouseEvent`
of the DevTools protocol, through `scripts/lib/headless-chrome.mjs`) was sent once, on 2026-12-19:
a page of the second graph dragged down over a paragraph and back was drawn where it was let go, and
no text was selected. With the script from before, the drag stopped at the graph's edge, and no text
was selected either.

## Running it

`npm run harnesses graph-block`, or serve the repository root (`python -m http.server 9998`) and
open <http://localhost:9998/test/manual/graph-block/>. It ends in `PASS — N checks` or
`FAIL — n of N`. No server, no login.

## Trusting it

With `74d2b083`'s `graph.scala.html` (`git show 74d2b083:app/views/Wiki/graph.scala.html`), the
inline script, put in place of this checkout's, it says `FAIL — 1 of 1`: there is no data element
to draw from. Put the file back with `git checkout` afterwards.

`?graph=` loads another copy of `AhaWiki.Graph.js`, and `?controls=` one of
`AhaWiki.D3CanvasControls.js`: a graph's script from before 2026-12-27 runs with today's controls, and
today's wants the `createPages` of controls from that day on. With `e9578d71`'s, from before the graphs
shared their mouse:

```bash
git show e9578d71:public/js/AhaWiki.Graph.js > test/manual/graph-block/_old.AhaWiki.Graph.js
node scripts/harnesses.mjs "graph-block?graph=_old.AhaWiki.Graph.js"
```

it says `FAIL — 9 of 26`: the page dragged off the graph and back, which stopped at the graph's
edge; the let go the page did not hear, after which the page went on being dragged; the three
positions of «Min degree», with no link left in any; and in both graphs the names, in the device's
`sans-serif`, and the page's own under its dot. `ae25d55d`'s, the last one before the pages were kept
in one place, fails all of them but the first two. Delete the file afterwards.
