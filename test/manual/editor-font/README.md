# Editor font harness

Opens the real editor scripts with the real `edit.css` and the wiki's fonts, and checks that
CodeMirror measures its letters in the font it draws them in.

Since 2026-12-21 the editor's text is in Ubuntu Mono, the wiki's code font (the `.monospace()`
mixin in `app/assets/_mixins.less`); before, it was Consolas, which a Windows machine has
installed. Ubuntu Mono is a web font of this server, and it comes after CodeMirror has measured
its letters, even when it is served at once. CodeMirror 5 does not measure them again by
itself, so it kept the fallback's width: Consolas's 7.7px against Ubuntu Mono's 7px at 14px,
which made the line-number column 2px too wide and the sideways scroll go some 10% past the
longest line. Clicks were not off, since CodeMirror measures a character when it is asked where
one is. `Wiki/edit.page.js` now refreshes the editor when an Ubuntu Mono face has loaded.

Three checks:

 * the editor is drawn in Ubuntu Mono -- its letters half as wide as they are high;
 * CodeMirror's own letter width, `defaultCharWidth()`, is the drawn one;
 * the sideways scroll (`.CodeMirror-sizer`'s `min-width`) ends within 4px of the longest line.

## Trusting it

Take `public/js/Wiki/edit.page.js` from before the refresh (`git show 5ef06bf7:public/js/Wiki/edit.page.js`)
and it says `FAIL — 2 of 3`: CodeMirror 7.70px against 7.00px drawn, and a scroll to 1238.6px
for a line that ends at 1124.0px. Those are this machine's numbers, with Consolas installed; a
machine without it falls back to its own monospace, whose width differs from Ubuntu Mono's too.

## Running it

`npm run harnesses` runs it with the others; it serves `fonts.css` with `font-display: block`, so
the font is always put in when it comes. Opened by hand from `python -m http.server 9998` at the
repository root (<http://localhost:9998/test/manual/editor-font/>), `fonts.css` is `optional` and
a first load may stay in the fallback; the first check then says so, and a reload has the font.

Nothing else: no Play server, no database, no login. The candidate lists the editor asks for are
`../editor-keys/empty.json`, and the attachment list and the preview it asks the server for are
not there, which the editor reports and this harness does not need.
