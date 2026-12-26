# [[OnThisDay]] harness

Draws the two things `[[OnThisDay]]` writes -- the front page's, about today and the days around it, and
the list a day page has under its See Also -- with the real stylesheets, in frames 1100px, 360px and
320px wide, in both themes, and measures and presses what is in them.

`front.html` and `day.html` are what the server draws of a made-up wiki on 2026-03-24;
`OnThisDaySpec` keeps them so. When the macro's markup changes, write them again:
`AHAWIKI_WRITE_FIXTURES=1 sbt "testOnly *OnThisDaySpec"`.

What is checked:

 * **It begins where the text of its section does**, and the card stands beside a box that floats at
   the right, not under it.
 * **The three days have the same of each page**: its picture's place, its name and what the day is to it.
   Today's line is of another colour, no day lies on another, and three days of a page or two are
   beside each other in a window with room for them.
 * **Every page's picture has the same place, in a poster's shape, and three are beside each other on a
   phone 360px wide**, and nothing is anywhere else once the pictures have come: the same page is drawn
   without them and every box compared.
 * **A page without a picture, and one whose picture does not come, has its class's mark** in that
   place; a picture that came covers the mark. A poster fills the place and a logo is whole.
 * **The words under a picture keep to its width**, the longest name and `시작·공개·끝 · 29년 전` too,
   no word of a name is cut, and how long ago is on one line.
 * **A mark is on the line of the first word of its page's name**, in the list.
 * **The names of the list are in one column**, that of a page with no year too, which has a dash.
 * **Nothing is to be scrolled sideways**, no word is past the edge, and every link can be pressed
   where it is drawn.

It exists because the drawing was chosen by the owner from pictures on 2026-12-27, of which the
logo's was wrong -- cut to its middle -- and because the card it replaced had stood 30px left of its
section's text since the day it was made, where no server-side spec could see it. For some hours of
that day the day before and the day after were a line each, without what the day is to a page, and
the owner missed it. What the macro shows and why it looks so is on the wiki page MacroOnThisDay.

## Running it

`npm run harnesses on-this-day`, or serve the repository root (`python -m http.server 9998`) and open
<http://localhost:9998/test/manual/on-this-day/>. It ends in `PASS — N checks` or `FAIL — n of N`.
`?keep` leaves the frames on the page to be looked at.
