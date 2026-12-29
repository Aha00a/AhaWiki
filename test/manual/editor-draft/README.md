# Editor draft harness

Opens an edit screen in a frame with the real editor scripts, types in it, reloads it, leaves it
and saves it, and checks what `public/js/Wiki/edit.draft.js` does with text that is typed and not
saved, without a server or a login:

 * **Asked about**: leaving is asked about from the first letter, and no longer once the text is
   typed back to what the page holds. A screen that is only opened asks nothing.
 * **Offered**: after a reload the editor holds the page's text, and a note offers what was typed.
   Put back, it brings the comment, the minor edit and who may read the page with it, and undo takes
   it out again. Discarded, it is not offered again.
 * **A page saved by someone else in between**: the note says so and leads to what changed. A newer
   revision whose text is the same is no change.
 * **Saving**: a save the server refuses keeps what was typed; one it takes is left without a
   question, and nothing is kept.
 * **Sections**: what is typed in one is offered neither in another nor on the whole page, and a
   section whose lines have moved is known by its text.
 * **Grids**: a cell of a table opened in the grid is text like any other, and what is put back is
   what the grid shows -- or the grid closes, when it is no table any more.
 * **An offer left unanswered** while something else is typed: neither is lost.
 * **Text the browser put back by itself**, as Firefox does on a reload, and **a browser that gives
   no `sessionStorage`**.

`../lib/edit-screen.html` is the edit screen: what `Wiki/edit.page.js` looks up, laid out by hand, with
the text, the revision and the lines its address asks for. It answers a save itself. It was this
harness's own `frame.html` until 2026-12-29, when `../editor-grid/` needed an edit screen too.

It exists because until 2026-12-27 a reload or a click on a link took what was typed without a word.
With `editDraft.saved()` taken out of `edit.page.js` it says `FAIL — 3 of 36`; with the text the page
was opened with read from `textarea.value`, which is what the browser put back, 2 of 36; with the
open grid left open when text is put back, 1 of 36.

Whether the browser really asks, this cannot see: it shows its question only to someone who has
pressed something in the page, and the harness cancels an event of its own instead. Looked at with
real key presses over the DevTools protocol on the day it was written.

## Running it

`npm run harnesses -- editor-draft`, or serve the repository root — `python -m http.server 9998`, the
`static` entry in `.claude/launch.json` — and open
<http://localhost:9998/test/manual/editor-draft/>. It ends in `PASS` or `FAIL`.
