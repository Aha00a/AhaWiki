# Heading fold harness

Draws the same text twice -- as a page, with the real `js.js`, and in the editor's preview, with the
real `Wiki/edit.page.js` -- and checks the folds `public/js/AhaWiki.Fold.js` gives both: a section
written `==>` is folded with what is under it, every heading has the button, and pressing it or the
heading opens and closes its section. On the page, an address naming a section inside folded ones
opens them all. In the preview, which is drawn again on every edit:

 * the cursor in a folded section's text opens the section, and the cursor on a heading's own line
   leaves it as it is, so `==>` is seen folded while it is written;
 * what the cursor opened and what the reader folded or opened stay so when the preview is drawn
   again, until the heading is written the other way -- `==` where it was `==>`, or back -- and is
   then drawn as written;
 * no Edit or Copy button: pressing one would leave the edit; nor room for one at a heading's end;
 * in a partial edit the preview follows the line the cursor is on, counted from 1 as the preview
   counts the section it was sent.

It exists because until 2026-12-20 the preview had no folds at all. `js.js` set them up once, when
a page loaded, and the preview is put in afterwards: `==>` showed open and no heading had a button.
The fold code moved from `js.js` to `AhaWiki.Fold.js` that day, and `edit.page.js` sets up each
drawing of the preview with it. Writing this harness also found the partial edit's preview following
a line `lineStart - 1` below the cursor, since 2026-05-31.

## What is real and what is not

Real: `js.js`, `AhaWiki.Fold.js`, `Wiki/edit.page.js` and the scripts it runs on (`../lib/edit-page.js`
lists them), CodeMirror, the stylesheets. The text is `source.txt`, and the preview is
`preview.html`, which is what `POST /preview` answers for it: `HeadingFoldPreviewSpec` fails when the
two part, and writes the file again with `AHAWIKI_WRITE_FIXTURES=1`. The page half is drawn from the
same markup, since the server writes a page as it writes a preview, less the line numbers.

Faked: the server. `$.post('/preview')` answers `preview.html` whatever was sent, or that file with
a heading's class changed, to stand for the heading written `==` where it was `==>`. The attachment
list is empty. A partial edit is a `lineStart` put on the form in front of the whole text.

## Running it

`npm run harnesses heading-fold`, or open <http://localhost:9998/test/manual/heading-fold/> with the
repository root served there. It ends in `PASS — 24 checks` or `FAIL — n of 24`.

## Trusting it

With the scripts of `b8de88de`, the commit before the change, the page's seven checks pass -- the
fold code moved without changing what a page does -- and the preview's first fails with no buttons
on its six headings, `==>` open. With only `getCurrentEditorLine` of that commit put back, the
partial edit's check alone fails: it follows line 6, not 2.
