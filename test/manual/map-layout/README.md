# Map layout harness

Draws a `#!Map` of 213 places from the markup `app/views/Wiki/map.scala.html` writes, with the real
stylesheets, `AhaWiki.Tablesorter.js` and `AhaWiki.StickyHeadings.js`, and measures where the map
and its table are in a window of each size. A frame is a window to a stylesheet -- its `vh` is the
frame's height -- so the page opens itself in frames, from 320x568 to 3840x2040.

It checks:

- in a window of 2,400px and more: the map and its table side by side, two parts to three; the map
  as high as the window under the bar, and so before the bar has been measured; the table fitting
  in its part; the map staying in the window while the table scrolls, and leaving with it at its end;
- in a narrower one: the map over its table, as wide as the block, 25/16 of its width high or three
  quarters of the window, whichever is less; with the map's top at the bar, the table's filters in
  the window;
- in both, the table's headings and filters staying under the bar;
- on a tablet and on phones, also a phone lying: the page no wider than the window;
- a page held to 960px in a wide window, as the button in the bar does: one over the other;
- a map in a cell of a table, where a `#!WikiSyntaxPreview` puts it: its cell as wide as the source
  beside it leaves it;
- a map after a contents box that floats: under it, at the page's full width;
- a window made narrower a few px at a time, past the width at which it is as high as wide: the map
  keeps its height.

Why it exists. From 2020 to 2026-12-26 a map was 9/16 of its width high, and 25/16 in a window
higher than wide. It was higher than a large window, so the table, whose filters it answers, was
never in sight with it, and one px of the window's width made it 2.8 times as high. What was chosen
instead, and what was not, is on the wiki page InterpreterMap, «지도의 크기와 자리». On its first run
the harness found that holding the map's height had made the map narrower: a browser keeps the
ratio, unless the width is said.

What it does not check: Google's map, for which it has no key -- what zoom a map of that size opens
at, and how many names there is room for. That wants the page itself, in windows of those sizes.
And fullscreen, which a headless Chrome refuses.

## Running it

`npm run harnesses map-layout`, or serve the repository root and open
`/test/manual/map-layout/`. It ends in `PASS — N checks` or `FAIL — n of N`. One page as a frame has
it is `?frame=page`, `?frame=contents` or `?frame=cell`, with `&width=960` for the narrow page.

## Trusting it

With one rule at a time taken out of the compiled stylesheets, it failed each time: the three
quarters (14 checks), side by side (9), the map's staying (6), the headings' (6), the block's width
asked rather than the window's (4), the exception for a cell (1), the clearing of a float (1).
