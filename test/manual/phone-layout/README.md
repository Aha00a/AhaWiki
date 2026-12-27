# Phone layout harness

Draws, in frames 360px and 320px wide, what a phone gets that a wide window does not, with the
real `app/assets/wiki.css`, `interpreter.css` and `public/js/js.js`. A frame is a window to the
stylesheet, so its `@media (max-width: 767px)` rules apply in it while the harness's own window is
wide. Chrome makes no window narrower than about 500px, which is why it is frames.

It checks, at each width:

- every field's text is 16px or more -- a sorted table's filter box, RecentChanges' limit, a
  Copyable's field. iOS Safari zooms the page in when a smaller one is pressed;
- the fold button AhaWiki.Fold.js puts on a heading, and the contents box's button, take a press 11px above
  and below their middle -- 24px, though they look as before -- and the heading's number beside
  the fold button can still be pressed. Asked by `pressedAt` of `test/manual/lib/floating-box.js`,
  which `scripts/click-sweep.mjs --phone --measure` asks every page of a site by;
- a picture wider than the page is drawn as wide as the page, and the page is no wider than the
  frame; so is an embedded page, an iframe 500px wide as a Facebook post is embedded, which keeps
  its height (since 2026-12-21: such a post pushed a page of aha00a.com sideways on a phone); and
  so is a Copyable longer than the page, in a numbered list, its field sized to its text by the
  real `AhaWiki.DomUtil.js`: the field is cut, its copy button still in reach (since the same day:
  three of them made aha00a.com's uBlock Origin 606px wide on a 360px phone);
- a `#!WikiSyntaxPreview`'s Raw stands above its Preview, as wide as it;
- a page history's rows are one line with their dates whole, a long comment wraps within 80% of
  the screen, and the table scrolls in its own box -- the one every `wikiTableSimple` is in --
  not the page;
- above the title, in a second frame with the real `AhaWiki.PageView.js` and the frame's words in
  Korean and again in English: who changed the page last, when, and the revision on one line
  (Korean; English may take two), without who made it or the words «last modified by»; the
  contents folded into a button that says so, at the right end of that line; the title right under
  that row; pressed, the contents open under the line, which takes the page's width again; pressed
  again, the button is back; and a page without contents has the line alone. The owner chose this
  on 2026-12-19 from three drawings (wiki page Dev Less, «휴대폰에서 지키는 것»). Before it, 12 of
  the 38 checks the harness then had failed against the stylesheets and scripts of `768ff0ed`;
- the scripts, which come after the page has been drawn, move nothing in it: a page of 240 titles of
  every length, a `#!Schema` box and a sorted table wider than a phone is drawn without them, then
  they are loaded, and each title, cell and paragraph is where it was, as large, its words
  beginning where they did -- here, and at 1100px as well. Among the titles are some whose Edit
  button takes a line of its own, which is where a phone's page jumped. And a title no button
  comes to, in a slide deck, a Paper or an example, has no room for one. A `#!WikiSyntaxPreview` at
  the top of that page stands beside the floating contents at 1100px from the start: until the box
  it scrolls in came from the server it was drawn under them and jumped up. (Since 2026-12-27; wiki
  page Dev Page, «글은 스크립트를 기다리지 않는다».)

- a cast, the actors and characters of a `#!Schema` box, stands in two columns, none of its names cut
  inside a word; and at 1100px in three. (Since 2026-12-27: it was three at any width, and at 360px
  the family names in capitals were cut, NAKAGAW over A. Three of the four widths failed then.)

Why it exists. A survey of 242 pages at 360px on 2026-12-19 (all of ahawiki.net and a sample of
aha00a.com) found each of those: filter boxes zooming iOS on 46 pages; a fold button 12px high
next to a link; a 632px screenshot making a page 674px wide; source code two or three letters to a
line; history dates on five lines and rows 170px high. Wiki page Dev Less, «휴대폰에서 지키는 것»,
has the rules and what was left alone.

The markup is what the server writes, put in by hand. `Wiki/history.scala.html`, InterpreterWiki's
contents box and InterpreterSchema's cast are copied; when one of them changes, change this with it.

## Running it

`npm run harnesses phone-layout`, or serve the repository root (`python -m http.server 9998`) and
open <http://localhost:9998/test/manual/phone-layout/>. It ends in `PASS — N checks` or
`FAIL — n of N`. No server, no login.

## Trusting it

With the stylesheets of `e9578d71` (`git show e9578d71:app/assets/wiki.css`, and `interpreter.css`
the same) put in place of this checkout's, it says `FAIL — 18 of 22`: every field under 16px, both
buttons too low to press beside, the picture wider than the page, Raw beside Preview, the history's
dates broken. Put the files back with `git checkout` afterwards.

With `wiki.css` of `737ba7ad` the last of them fail, at all three widths: 257 of the 269 places move
at 360px. The scrollbar this browser gives the box a wide table scrolls in is taken away for that
check: a phone draws it over the page, and here it is 15px high.

With the `wikiTableSimpleScroll` boxes taken out of `arriving` in `index.html`, as the server wrote
it until 2026-12-27, the 1100px one fails: `js.js` puts them in and what is under the contents moves up.
