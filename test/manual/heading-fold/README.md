# Heading fold harness

Draws the same text twice -- as a page, with the real `js.js`, and in the editor's preview, with the
real `Wiki/edit.page.js` -- and checks the folds `public/js/AhaWiki.Fold.js` gives both: a section
written `==>` is folded with what is under it, every heading has the button, and pressing it or the
heading opens and closes its section. On the page, an address naming a section inside folded ones
opens them all. A page is drawn before its scripts have come, so it is looked at before that and after:

 * as the server writes it, with the class `_base.scala.html` puts on `<html>`: the same sections are
   folded, by the stylesheet, as `AhaWiki.Fold.js` folds once it is there, and no heading moves or
   changes when it does;
 * without that class, which a reader without scripts is never given, every section is open; and so
   are those in a Paper, a slide deck and an example, where nothing folds;
 * once `AhaWiki.Fold.js` has set the page up the class is gone, and if that file never comes the
   class goes when the page has loaded, so no section stays hidden with nothing to open it.

In the preview, which is drawn again on every edit:

 * the cursor in a folded section's text opens the section, with those around it, for as long as it
   is there; once it has left they are as they are written, or as the reader left them. The cursor on
   a heading's own line leaves that section as it is, so `==>` is seen folded while it is written;
 * what the reader folded or opened stays so when the preview is drawn again, until the heading is
   written the other way -- `==` where it was `==>`, or back -- and is then drawn as written;
 * no Edit or Copy button: pressing one would leave the edit; nor room for one at a heading's end;
 * in a partial edit the preview follows the line the cursor is on, counted from 1 as the preview
   counts the section it was sent.

A second text is for the preview alone. It has several sections written `==>`: two one after the other,
a higher one after them with another in it, and two of one title. The cursor is put on every line of
it, down the text and up again, and on each line the folds are held against what the text alone says
they are to be, and the line the preview marks against the cursor's own. Its line numbers are the
hard ones: it begins with two `#!` lines, which the server takes off before it counts, and the lines
of its contents, of a page it includes and of a quote in it are numbered from 1 again. Three lines
are added at the end of a section, and the folds looked at before the preview has them and after.

It exists because until 2026-12-20 the preview had no folds at all. `js.js` set them up once, when
a page loaded, and the preview is put in afterwards: `==>` showed open and no heading had a button.
The fold code moved from `js.js` to `AhaWiki.Fold.js` that day, and `edit.page.js` sets up each
drawing of the preview with it. Writing this harness also found the partial edit's preview following
a line `lineStart - 1` below the cursor, since 2026-05-31. And until 2026-12-27 a page's own `==>` was
drawn open for as long as its scripts took to come, and then closed as the reader looked on: on a
phone, a section of 6,579px on aha00a.com's Boycott became one of 37. The second text came the same
day, when the wiki's owner found that several folded headings did not fold in the preview: what the
cursor opened had been kept as if the reader had opened it, so each section it had passed stayed
open, and a line added at the end of one opened the next. Until then a check here had asked for the
first of those: that what the cursor opened stays open.

## What is real and what is not

Real: `js.js`, `AhaWiki.Fold.js`, `Wiki/edit.page.js` and the scripts it runs on (`../lib/edit-page.js`
lists them), CodeMirror, the stylesheets. The texts are `source.txt` and `several.txt`, and their
previews are `preview.html` and `several.html`, which are what `POST /preview` answers for them:
`HeadingFoldPreviewSpec` fails when a text and its preview part, and writes the previews again with
`AHAWIKI_WRITE_FIXTURES=1`. The page half is drawn from the first one's markup, since the server
writes a page as it writes a preview, less the line numbers. The lines that put the class on `<html>`
and take it away are read from `_base.scala.html` and run.

Faked: the server. `$.post('/preview')` answers one of the two files whatever was sent, or `preview.html`
with a heading's class changed, to stand for the heading written `==` where it was `==>`, or
`several.html` with the numbers of its later lines raised, to stand for lines added above them. The
attachment list is empty. A partial edit is a `lineStart` put on the form in front of the whole text.

## Running it

`npm run harnesses heading-fold`, or open <http://localhost:9998/test/manual/heading-fold/> with the
repository root served there. It ends in `PASS — 42 checks` or `FAIL — n of 42`.

## Trusting it

With the scripts of `b8de88de`, the commit before the change, the page's seven checks pass -- the
fold code moved without changing what a page does -- and the preview's first fails with no buttons
on its six headings, `==>` open. With only `getCurrentEditorLine` of that commit put back, the
partial edit's check alone fails: it follows line 6, not 2.

Before the change of 2026-12-27 four of the checks on a page without its scripts failed. With it, each
part taken away alone fails at least one: the class of a section under a folded one, the faint title,
each of the three places where nothing folds, and what puts the class on and takes it away.

With `AhaWiki.Fold.js` and `Wiki/edit.page.js` of `5d2b4d1a`, from before what the cursor opens was kept
apart from what the reader does, ten of the preview's checks fail. Here too each part taken away alone
fails at least one: letting go of what the cursor has left, not following an old preview's numbers,
the `#!` lines taken off, the numbers of the contents, of a macro and of a block left out, a heading's
own line leaving its section as it is, and a press that folds the section the cursor is in.
