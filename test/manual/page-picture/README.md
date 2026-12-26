# Page picture harness

Draws the picture a page's `#!Schema` block names (`image`, `logo`) in the three places a reader meets
it, with the real stylesheets and scripts: the block itself, the card of a link to the page
(`AhaWiki.PageView.js`) and the page's dot in the Adjacent Pages graph
(`AhaWiki.AdjacentPagesGraph.js`). It draws each in the light theme and in the dark one, and reads
what is behind the picture -- the graph's off its canvas. And it draws a film's whole page, and a text
with pictures in it, before their pictures have come and after, and measures what moved.

What is checked:

 * **In the light theme nothing has changed**: the box puts nothing under a picture, and the card and
   the graph have the ground they had.
 * **In the dark theme a logo that is dark letters on nothing reads in all three**, on one ground,
   `--color-picture-bg`.
 * **An `.svg` has some of that ground around it** in the box, 8px, and does not grow out of its cell
   for it.
 * **A poster is as large as in the light theme**, with nothing around it. It covers its ground.
 * **The words in place of a picture that did not load** can be read on the ground.
 * **The graph and the card show a logo whole, and a poster's middle**, in both themes. A logo is a
   picture whose address says so, by `.svg` or by the `.svg.png` Wikimedia makes of one; the harness
   has a square one with the first ending and one five times as wide as it is high with the second,
   each the picture of a graph's first page. Their corners have to be inside the dot and near its
   edge. The poster is green in the middle and red at either side, and its dot has to be green all
   around. In the card a logo has 8px of the ground around it and is as large as a poster.
 * **The graph shows a logo whose file says no size as it shows one that does.** The two are one
   drawing, `dark-letters.svg` with a width and a height and `dark-letters-no-size.svg` with a
   `viewBox` only, and the letters have to begin equally far from the middle.
 * **A picture whose size the page says has its place before it comes.** `film.html` is what the server
   draws for a page with a `Movie` block, a poster and two logos in it, and a `Rating` block under that;
   `ServicePictureSizeSpec` keeps it so, having had this directory's `poster.png`, `dark-letters.svg`
   and `dark-letters-no-size.svg` asked how large they are. It is drawn in a frame 1100px wide in the light theme
   and in one 360px wide in the dark, far enough down that the browser leaves the pictures for later,
   and every title, name, value, box, paragraph and Edit button is where it was once they have come.
 * **It is as large as one whose size nobody knew**, and in its own shape. For the logo that says its
   shape alone that is 230px wide, the least a block draws a picture at. The server takes it for one of
   that width (`PictureFile.WidthOfShape`), and this is what fails when the stylesheet's `min-width`
   comes to be less.
 * **What is under one of no known size goes down when it comes, and takes its Edit button along.** The
   same page with the sizes taken out, which is what a page is until its pictures have been asked.
 * **The pictures in a text have their places too.** `text.html` is what the server draws for a page
   with ten `[[Image]]` in it, kept so by the same spec. Eight are looked at before they come: at
   their own width and at one the author gave, in pixels and in percent, in a line of words, in the
   cells of a table, in a list, and one of the wiki's own files, which is wider than a phone. No
   title, paragraph, cell or item moves when they come. The one in percent in a cell is there because
   its column is as wide as the picture is by itself: a first version said only the proportions of such
   a picture, and the column was as wide as its words until it came.
 * **Each is then drawn as if nobody had known its size**, as large as on the page with the sizes taken
   out, and is no longer held to the size that kept its place. Also the last two, whose places are not
   looked at because they cannot be right: one whose file has been replaced by another since it was
   asked, and one that is gone, where the fallback stands.

It exists because until 2026-12-26 the letters of macOS's, GitHub's, Node.js's and some thirty more
pages' logos could not be seen in the dark theme, on the pages themselves, in the cards or in the
graph, and nothing said so. How the ground was chosen, and what was not, is on the wiki page Dev
Theme Support, «그림의 바탕»; that black and white letters both show on it at every hue is
`test/theme.oklch-contrast.test.mjs`'s to check.

The checks of a logo's shape came the same day. Until then the graph and the card cut a logo to its
middle, and Ubuntu's said «Ubu»; the owner chose to have it whole. And the graph drew the top left
corner of a logo that says no size -- eighteen of aha00a.com's, in either theme, and Go's dot was
blank. It told the canvas which part of the picture to draw, in the picture's own pixels, and such a
file has none; Chrome measured the part in the canvas's. The wiki page MacroAdjacentPages has the
rest, «점의 그림».

The film's page came on 2026-12-27. Until then no picture said how large it is, and on some 630 pages
everything under a poster went down 340 to 370px when it came, while the Edit button of the box under
it stayed up there until the page was scrolled. The text came the same day: the pictures in the texts of
42 pages did the same, and the end of one went down 7,808px. The wiki page Dev Page has how, and what
was not chosen, «글은 스크립트를 기다리지 않는다».

## Running it

`npm run harnesses page-picture`, or serve the repository root (`python -m http.server 9998`) and
open <http://localhost:9998/test/manual/page-picture/>. It ends in `PASS — N checks` or
`FAIL — n of N`, drawn in the dark theme; `?theme=light` leaves it in the light one.

## Trusting it

`?from=` takes the three stylesheets, the graph's script and `js.js` from another directory. With the
ones from before the first change:

```bash
mkdir test/manual/page-picture/_old
for f in app/assets/less.css app/assets/wiki.css app/assets/adjacent.css public/js/AhaWiki.AdjacentPagesGraph.js public/js/js.js; do
  git show ee8512c9:$f > test/manual/page-picture/_old/$(basename $f)
done
node scripts/harnesses.mjs "page-picture?from=_old/"
```

it says `FAIL — 11 of 31`: every check of the dark theme but the poster's and the missing picture's,
the logo without a size, a whole logo in the graph and in the card, and three of the film's page: at
either width the poster comes out squeezed to the height the page says, and at 1100px the Rating
box's Edit button is left 321px above its box. With the files of `231fc653` it is 6, without the dark
theme's; with those of `69013841` 5, the logo without a size drawn right as well; and with those of
`ae25d55d` only the film's 3. Delete the directory afterwards.

That nothing moves is not among them, because the sizes are in `film.html` and `text.html` and no old
file takes them out: the last check of either, of the same page without them, is what says that the
measuring sees a page move. With every `contain: size; contain-intrinsic-size: …` taken out of
`text.html`, which leaves its pictures their proportions, it is `FAIL — 2 of 31`: 40 of the text's 44
things move at either width.

The frame is `test/manual/lib/framed-page.js`.

## What it cannot see

Whether the server knows the size of a real page's pictures: a log line `PictureSize` for each it has
asked, wiki page Dev Cache.

Paper. The dark theme's tokens are under `@media screen`, so a page printed from it prints its
pictures on white, and nothing here prints. And whether a logo looks right on the ground: the
harness's own is two black bars.
