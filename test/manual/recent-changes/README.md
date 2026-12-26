# Recent changes harness

Draws `[[RecentChanges]]` from the template that writes it, with the real
`public/js/AhaWiki.RecentChanges.js` and stylesheets, at twelve widths, and answers `/api/change`
itself with a made-up wiki's edits:

 * **At every width**: nothing to be scrolled sideways, no page's name cut inside a word, no date and
   no revision on two lines, no cell's text on another's, no revision's number out of its cell.
 * **A table or a few lines to an edit**: which of the two it is on either side of 1,000px, what is
   written out only from 1,400px on, how high a short edit is, how much room the comments have.
 * **What a row says**: which edits are one row, that its link leads to all of what they changed,
   the day written once, the marks of a minor edit and of the API, a name that reads like markup.
 * **The form**: a box ticked asks again, the answer to the last question is the one shown whatever
   the order they come in, and a refusal says so.

It exists because until 2026-12-27 the list cut names inside words -- 38 of 94 on aha00a.com in a
window of 1,280px -- and was a table 760px wide on a phone, one edit to a screen, and nothing said
so: the script that fills it stood in the page, and could not be run without a server.

With `word-break: break-word` back on the cells it says `FAIL — 10 of 124`; with the row's link
beginning at its first revision, 1 of 124; without the count of questions, 2 of 124.

`?theme=dark` draws it in the dark theme, to look at.

## Running it

`npm run harnesses -- recent-changes`, or serve the repository root — `python -m http.server 9998`,
the `static` entry in `.claude/launch.json` — and open
<http://localhost:9998/test/manual/recent-changes/>. It ends in `PASS` or `FAIL`.
