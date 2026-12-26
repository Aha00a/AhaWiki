# PageMap harness

Draws `[[PageMap]]` of a made-up wiki of some 800 pages in thirty groups with the real
`public/js/AhaWiki.PageMap.js`, from the markup `app/views/macros/PageMap.scala.html` writes, and
reads what was drawn off the canvas: it wraps the canvas's own `arc`, `fill` and `fillText`, so
nothing is asked of the script.

It checks:

- the map is laid out in slices, and the page is never kept from anything else for long;
- the whole of it is in sight at first, in a wide canvas and in one as wide as a phone's, and stays
  so when the canvas changes size;
- each region of ten pages or more has its first page's name over it, after what its pages are where
  the server says so, or the region's title, which is no page's name and nothing to press; no name
  lies on another or is cut at the edge, zoomed in or not;
- zoomed in, more of the pages in sight have their names;
- a page pointed at by its name leaves the names of the pages linked with it or sharing a value with
  it, and no other's;
- pressed on a page and moved, the mouse moves the map, and that is no click; a click on a name goes
  to the page;
- the button for the whole map brings it back, and a change of theme draws it in the theme's colours;
- the names are in the typeface of the text around the map, though that is a web font that comes after
  the page has been drawn (`graph-touch` tells why);
- a map put in after the page has loaded, as the editor's preview does, is drawn when asked, and
  asking twice draws it once; one that another has replaced is laid out no further, and neither a
  font that comes nor a change of theme draws it;
- a small wiki has every page named, and nothing throws. One name holds a quote, a backslash and
  `</script>`.

Why it exists. PageMap was `#!Graph`'s drawing until 2026-12-26, and became a map of its own that
day. On its first runs this found two faults that a picture of the map did not show: the canvas
telling its size was taken for a reader changing the view, so the map was not whole at first; and a
name pointed at was written again on the other side of its dot, from under the mouse, so the click
after it went nowhere. The checks of the maps replaced came with a review the same day: every pause
in the typing left one more map to be laid out, and each font that came drew them all.

What it does not check: which pages are on the map and how they are grouped, which is the server's
(`MacroPageMapSpec`, `PageGroupsSpec`); fingers, which every graph has from the same function
(`graph-touch`); and whether the map looks well, which wants a person. `?map=` and `?controls=` load
another copy of either script, to see the checks fail.

Run it with `npm run harnesses page-map`, or serve the repository and open
`/test/manual/page-map/`.
