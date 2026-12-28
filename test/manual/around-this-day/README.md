# [[AroundThisDay]] harness

Draws the two things `[[AroundThisDay]]` writes -- the front page's card, about today and the days around
it, and the posters of one day alone, as a day page has them under its See Also -- with the real
stylesheets, in frames from 1100px to 320px wide, in both themes, and measures and presses what is in
them.

`front.html` and `day.html` are what the server draws of a made-up wiki on 2026-03-24;
`AroundThisDaySpec` keeps them so. When the macro's markup changes, write them again:
`AHAWIKI_WRITE_FIXTURES=1 sbt "testOnly *AroundThisDaySpec"`.

What is checked:

 * **It begins where the text of its section does**, and the card stands beside a box that floats at
   the right, not under it.
 * **The three days are one under another at any width**, and have the same: of each page its picture's
   place, its name and what the day is to it, and every day page. Today's line is of another colour. The
   card of a `--MM-DD` page is this one with other words for its days, and one of more days,
   `[[AroundThisDay(3)]]`, is this one with more of them, so neither is drawn here.
 * **Every page's picture has the same place, in a poster's shape**, and nothing is anywhere else once the
   pictures have come: the same page is drawn without them and every box compared.
 * **In a window up to 768px wide a day is one row, pushed sideways, with 13px of the next poster in
   sight**, whatever the width, and none when that is all: three and a corner on a phone 360px wide. The
   row cannot be pushed up or down, and pushing it moves nothing else. In a wider window all of a day is
   in sight.
 * **A page without a picture, and one whose picture does not come, has its class's mark** in that
   place; a picture that came covers the mark. A poster fills the place and a logo is whole.
 * **A day page has its words in that place**, as many whole lines as there is room for, or a picture there
   and a line of them under its year, or a mark when nothing is written.
 * **Under a picture are a line for the name, one for the date and one for what the day is to the
   page**, a longer one cut with an ellipsis; a day page's date is its name, so it has a line fewer.
   Every date is whole, its year, month and day, and so is the one over each day, `어제 2026-03-23`,
   of which the month and day are the link. Until 2026-12-29 the day said `어제 03-23` and a poster
   `공개 · 2018`, on one line; the owner would have the date whole in both places, and on that one line
   a whole date left the words no room -- run here, a phone's 공개 was cut away and could not be
   pressed -- so the date has a line of its own.
 * **The page is not to be scrolled sideways**, nothing is past the macro's edge, and every link can be
   pressed where it is drawn, once its row is pushed to it.

It exists because the drawing was chosen by the owner from pictures on 2026-12-27, of which the
logo's was wrong -- cut to its middle -- and because the card it replaced had stood 30px left of its
section's text since the day it was made, where no server-side spec could see it. For some hours of
that day the day before and the day after were a line each, without what the day is to a page, for
some more the day pages were a line of years, and then only today had them; the owner missed each.
The rows with a corner of the next are the owner's of that evening, and so are the single lines.
What the macro shows and why it looks so is on the wiki page MacroAroundThisDay.

## Running it

`npm run harnesses around-this-day`, or serve the repository root (`python -m http.server 9998`) and open
<http://localhost:9998/test/manual/around-this-day/>. It ends in `PASS — N checks` or `FAIL — n of N`.
`?keep` leaves the frames on the page to be looked at.
