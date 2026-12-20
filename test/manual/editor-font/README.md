# Editor font harness

Opens the real editor scripts with the real `edit.css` and the wiki's fonts, and checks that
CodeMirror measures its letters in the font it draws them in, and that Korean in it is drawn in
Nanum Gothic Coding.

Since 2026-12-21 the editor's text is in the wiki's code font (the `.monospace()` mixin in
`app/assets/_mixins.less`): Ubuntu Mono, and Nanum Gothic Coding for Korean, which Ubuntu Mono
has none of. Before, it was Consolas, which a Windows machine has installed, with Korean in
whatever monospace the device had -- GulimChe on a Korean Windows.

Both are web fonts of this server, and they come after CodeMirror has measured its letters, even
when they are served at once. CodeMirror 5 does not measure them again by itself, so it kept the
fallback's width: Consolas's 7.7px against Ubuntu Mono's 7px at 14px, which made the line-number
column 2px too wide and the sideways scroll go some 10% past the longest line. Clicks were not
off, since CodeMirror measures a character when it is asked where one is. `Wiki/edit.page.js` now
refreshes the editor when a face of one of the families in its own `font-family` has loaded.

Four checks:

 * the editor is drawn in Ubuntu Mono -- its letters half as wide as they are high;
 * CodeMirror's own letter width, `defaultCharWidth()`, is the drawn one;
 * Korean is drawn in Nanum Gothic Coding, a syllable as wide as two letters, so a line that
   mixes the two keeps its columns;
 * the sideways scroll (`.CodeMirror-sizer`'s `min-width`) ends within 4px of the longest line.

The page says `lang="ko"`, as the wiki's pages do: which font a browser takes for Korean that
the stack lacks depends on it, and on a page in English this machine drew it 12.88px wide.

## Trusting it

Take `public/js/Wiki/edit.page.js` from before the refresh (`git show 5ef06bf7:public/js/Wiki/edit.page.js`)
and it says `FAIL — 2 of 4`: CodeMirror 7.70px against 7.00px drawn, and a scroll to 1238.6px for
a line that ends at 1124.0px. That line is of digits, and the line of Korean is kept shorter: a
longer one had CodeMirror widen to it as it drew it, and the overrun no longer showed. Take
`app/assets/edit.css` from
before Nanum Gothic Coding (`git show 78c817f5:app/assets/edit.css`) and it says `FAIL — 1 of 4`:
Nanum Gothic Coding not loaded. The syllable is 14px there too, since GulimChe's is; on a machine
without it the width differs as well. Those are this machine's numbers, with Consolas and GulimChe
installed; a machine without them falls back to its own monospace.

## Running it

`npm run harnesses` runs it with the others; it serves `fonts.css` with `font-display: block`, so
the fonts are always put in when they come. Opened by hand from `python -m http.server 9998` at
the repository root (<http://localhost:9998/test/manual/editor-font/>), `fonts.css` is `optional`
and a first load may stay in the fallback; the first check then says so, and a reload has the
font.

Nothing else: no Play server, no database, no login. The candidate lists the editor asks for are
`../editor-keys/empty.json`, and the attachment list and the preview it asks the server for are
not there, which the editor reports and this harness does not need.
