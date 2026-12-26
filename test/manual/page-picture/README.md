# Page picture harness

Draws the picture a page's `#!Schema` block names (`image`, `logo`) in the three places a reader meets
it, with the real stylesheets and scripts: the block itself, the card of a link to the page
(`AhaWiki.PageView.js`) and the page's dot in the Adjacent Pages graph
(`AhaWiki.AdjacentPagesGraph.js`). It draws each in the light theme and in the dark one, and reads
what is behind the picture -- the graph's off its canvas.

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

## Running it

`npm run harnesses page-picture`, or serve the repository root (`python -m http.server 9998`) and
open <http://localhost:9998/test/manual/page-picture/>. It ends in `PASS — N checks` or
`FAIL — n of N`, drawn in the dark theme; `?theme=light` leaves it in the light one.

## Trusting it

`?from=` takes the three stylesheets and the graph's script from another directory. With the ones
from before the change:

```bash
mkdir test/manual/page-picture/_old
for f in app/assets/less.css app/assets/wiki.css app/assets/adjacent.css public/js/AhaWiki.AdjacentPagesGraph.js; do
  git show ee8512c9:$f > test/manual/page-picture/_old/$(basename $f)
done
node scripts/harnesses.mjs "page-picture?from=_old/"
```

it says `FAIL — 8 of 13`: every check of the dark theme but the poster's and the missing picture's,
the logo without a size, and a whole logo in the graph and in the card. With the files of `231fc653`
only the last three, and with those of `69013841` only the last two. Delete the directory afterwards.

## What it cannot see

Paper. The dark theme's tokens are under `@media screen`, so a page printed from it prints its
pictures on white, and nothing here prints. And whether a logo looks right on the ground: the
harness's own is two black bars.
