# Print harness

Draws a whole wiki page as a sheet of paper has it, without a server or a login, and checks what
is on the sheet and what is not:

 * **What is for a screen is not on paper**: the bar at the top, the link that skips to the text,
   the line of how far the page is scrolled, the button to the top, the notice over an old
   revision, the box of who changed the page, the footer, the button of the contents, the row of
   filters of a table, the Copy button of a block.
 * **Each of those is on the screen first.** A thing that is not on the page at all would be «not
   on paper» too, so every one is looked for before the sheet is.
 * **What a page says is on paper**: its title, a table's rows, a block of code, and the contents
   as a list of the page's headings -- also on a sheet as narrow as a phone.
 * **A table to sort has no arrows over its headings and no hand**, the page no shadow round it,
   and nothing is wider than the sheet.

Twice: at 794px, which is a sheet of A4 at the 96 to an inch a browser counts, and at 360px,
which is what a page printed from a phone is laid out for.

The page exists because nothing looked at a page in print until 2027-01-02. The stylesheets have
some thirty rules under `@media print`; that day three `!important` came out of the ones that hide
the bar, the footer, the contents' button and the button to the top, and what measured the result
was a script written for the day. The contents of a narrow sheet are the one thing that changed
then: a phone folds the list away behind a button, paper hides the button, and until that day a
page printed from a phone had neither.

The result is printed under the page as `PASS`/`FAIL` lines, and the last line counts them.

## How a page is on paper here

A page cannot ask its browser for the print medium; that takes DevTools. So
`test/manual/lib/paper-medium.js` rewrites the conditions of the rules the page has loaded:
`print` becomes every medium, a condition that names `screen` becomes none, and one that names
neither -- a width alone -- stays. What is drawn after that is what the rules give paper.

What that does not see: the sheet itself. Nothing is cut into pages here, so where a page breaks
(`break-after` of a `#!Paper` or a `#!Slide`) is not looked at, nor a browser's own header and
footer. `test/manual/paper-contract/` measures a `#!Paper`'s layout, on a screen.

## The page

`page.html` is a page as the server writes it, from `<html>` to the footer: an old revision of a
page with eight headings, a table and a block of code, opened by someone who may edit it.
`PrintedPageSpec` writes it and fails when the server's page is another than the file's:

    AHAWIKI_WRITE_FIXTURES=1 sbt "testOnly *PrintedPageSpec"

The versions its stylesheets and scripts are asked for with are taken out of the file, and the
time its footer says. The harness gives it this checkout's stylesheets (`app/assets/*.css`) and
runs its scripts, which is what puts the contents' button, the Copy button and the row of filters
where they are. A few of those scripts ask the server for something; nobody answers, and nothing
here needs the answer.

## Running it

    npm run harnesses -- print                  # or every harness, without a name
    npm run harnesses -- "print?medium=screen"  # the stylesheets left as they are: «on paper» fails

By hand: a static server at the repository's root (`python -m http.server 9998`), then
`http://127.0.0.1:9998/test/manual/print/`.

## When it fails

 * `on a screen … is there` -- the page has not got the thing, so paper cannot be asked about it.
   The server's markup or a script changed: write `page.html` again, and see whether the selector
   in `index.html` still names what the stylesheet hides.
 * `on paper … is not` -- a rule shows it that the print rule does not outrank. The way out is not
   `!important`: say in the rule that shows it that it is for a screen (`@media screen`), as the
   contents' button and the button to the top do. Wiki page Dev Less, «`!important` 는 선택자로 이길
   수 없는 것에만».
