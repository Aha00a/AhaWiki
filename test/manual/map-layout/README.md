# Map layout harness

Draws a wiki page with a `#!Map` of forty made-up places in a window of each size -- a frame is a
window to the stylesheet and to the scripts -- with the real stylesheets, `AhaWiki.Map.js` and the
scripts a page has, and measures and presses what is in it.

- `places.html` is what `app/views/Wiki/map.scala.html` writes, written by `InterpreterMapSpec`,
  which fails when the template writes something else. `AHAWIKI_WRITE_FIXTURES=1` before
  `sbt "testOnly *InterpreterMapSpec"` writes it again.
- `nearby.html` is the small map under a page that says where it is (`MacroNearbyPlaces`): the page's
  own place and the ten places near it, written by `NearbyPlacesSpec` the same way. `page.html` draws
  it with `?map=nearby.html&home=yes`.
- `page.html` is the page around it. It takes what a wiki page's address does (`?Score=>=8`,
  `?mapView=table`), and `?theme=dark`, `?width=960`, `?in=cell` (a cell of a
  `#!WikiSyntaxPreview`), `?in=contents` (after contents that float), `?google=no` and `?scripts=no`
  (as the server writes it, before any script has run). `places.html` is of a map that names its home
  (`home=`), and opens round it with `?home=yes`; without that, as one that names none. Its clock says
  Saturday 2026-12-26, 18:00 in Korea.
- `../lib/google-map.js` stands in for Google's API, of which it has what `AhaWiki.Map.js` uses: a
  map that is dragged and zoomed, with Google's projection, its panes, and its buttons and links where
  and when Google puts them. No streets. Its head says what it does because the real one was seen to.

It checks:

- in windows from 3840x2040 to 1024x768, the list beside the map: the map as high as the window
  under the two bars, at first with six places in ten in sight inside the window; while the list
  scrolls, the bar, the list's heading and the map staying, and the map leaving with the list's end;
- in narrower ones, down to 320x568, and on a phone on its side, the map over its list, staying at
  the top of the window while the list scrolls under it, unless the window is less than 600px high;
  every field 16px or more;
- in all of them: the bar, the list and the map standing where the server's page has them before a
  script has run, and the bar and the list there even before the map's place, which is written after
  them, has come; the page no wider than the window, no button on another or under the block's Edit,
  the field to look in saying so whole, the list of exactly the places whose dots are in sight, and
  what the keyboard reaches in it and in its heading stopping where it can be seen;
- on the map: the wiki's buttons written as the rest of the page and not as Google's are; the one for
  the places nearby 10px beside Google's for the whole screen, or 10px from the map's edge in a browser
  that has none, as an iPhone's; Google's logo and terms without the wiki's mark for links to other
  sites;
- and its names, at first, a zoom nearer, a zoom farther out and after a drag: none on another name or
  on another place's dot, and each whole or not there -- none cut by the map's edge, none under a
  button or the logo;
- with all forty in sight, no dot under a button; and each place's window, on seven sizes of map: whole,
  on the map, under none of the buttons on it, and nothing in it to scroll, but for one place on the
  smallest phone; every link and button in it to be pressed; the same with the dot in each corner of the
  map, under two lines of buttons; and between those buttons a press being the map's;
- what is asked for -- a score, a tag, been there or not, open now, words, a filter of the table --
  giving the same places in the list, on the map and in the table, and being in the page's address;
  an address that asks for something; the map going to what is found elsewhere, and back; which places
  are open now, reckoned here from the hours in the table;
- a map that names its home, in eight windows: opened on the home and the places nearest to it, as near
  as the streets have names, or as three of them have room; the home a house, with its name, over all
  the other dots and the last in the list, whatever is rated; what is asked for looked for there first,
  and elsewhere when it is not there, and from there back;
- a year: the years the places were gone to, each with how many places; one chosen, the places gone to
  in it in the list, on the map and in the table, each row saying how often in that year, the most
  visited first by that year's visits, and the year in the page's address; an address that asks for one;
- the small map: no bar, no heading over the list and no table; its list of the ten places near the
  page's own, the nearest first, each saying how far it is; the map holding them all, with the page's
  own place a house; beside the list and as high as it, or over it on a phone; in a window lower than
  the list, as high as the window and staying in it; a place pressed opened; and with no map the list
  still there; after a box that floats at the right, as a place's `#!Schema` is (`?in=box`), beside the
  box, under it when less than 480px is left beside it, and a `#!Map` under it as it was;
- the places that have gone out of business: a kind of their own to choose, counted apart from those been
  to; not in the list, on the map or in the table until they are asked for, by their button, by a year
  or by words, and not by a score; a crossed-out shop for a score and the name crossed out, in the
  list, on the map and in the window; never open, and never the one the button picks; in the dark
  theme on a dark ground;
- the button that picks one, with the dice held: it opens a place of the list, another when pressed
  again and never the home, and brings its row to where it can be seen, beside the map and under one
  on a phone, where the button is the first of its row; of what is asked for it opens the one place
  that answers it, and with none it is not to be pressed; behind the table it is not there; with no
  map it marks the row;
- a page loaded again: a map that was moved as it was left, and with its way back when it had gone for
  what is asked for; one that nobody has moved opened by its rule, in a window turned on its side;
- the map dragged, taken to a part of the city; the dots small with all forty in sight,
  and large with four; a place pointed at, reached with the keyboard, opened, closed with Escape, and
  rated; the table in the map's stead; the reader's own place, with something asked for before it; Google not coming, or
  refusing the site's key; the dark theme, of the map and of Google's buttons, and the theme changed.

The frames are drawn small, so that all of each is in the harness's own window: a map is loaded when it
comes near the window, and what lies outside this page's is near none.

What it does not check: Google's own map -- how it looks, and what a finger does on it. That wants
the page itself, and is worth the trouble: when this map was first drawn with Google's, on an instance
that had been deployed and was not serving yet (wiki page Dev Deploying), every check here passed and
five things were wrong. The wiki's buttons were 11px Arial, the one for the places nearby stood at the
map's edge over Google's, every third name on a phone was cut or covered, Google's logo wore the mark
for outer links, and its buttons were white in the dark theme. The stand-in does as Google's map did
since, and each has its check. Fullscreen itself is not checked either: a headless Chrome refuses it.
Nor what only a real mouse does. A window closed with one gives its row a focus that is not to be seen,
and until later that evening the row's dot stayed as large as one pointed at, with its ring and its name;
the harness says itself whether the focus is seen, and the mouse was sent through the DevTools protocol.
That mouse found that some windows could not be closed at all: with nine buttons for the parts of the
country, on two lines, the box around them lay over the window's own button, and nothing showed it. The
harness had asked whether a button lay over a window and not whether what is in one can be pressed.

## Why it exists

From 2020 to 2026-12-26 a map was 9/16 of its width high, and 25/16 in a window higher than wide: in
a large window higher than the window, so the table, whose filters it answers, was never in sight
with it. The first version of this harness, that day, measured where the map and its table were. The
same evening the owner chose the list beside the map in the table's stead (wiki page InterpreterMap,
«지도와 목록»), and this was written with it. On its first runs it found a filter that could not be
taken off, because tablesorter's `setFilters` does nothing when the last filter is emptied; an
exception when Google refuses the key with the map drawn; and small dots that took a press 21px
wide, not 24.

## Running it

`npm run harnesses map-layout`, or serve the repository root and open `/test/manual/map-layout/`.
It ends in `PASS — N checks` or `FAIL — n of N`. To look at the page itself, open
`/test/manual/map-layout/page.html`.

## Trusting it

It has been seen to fail. On 2026-12-26 one rule or line was taken out at a time, the files on disk as
they were, and each of the sixty was found:

| taken out | what failed |
|---|---|
| `position: sticky` of the bar; the map's `top` | the bar, the list's heading and the map stay while the list scrolls |
| `scroll-margin-top` of the list; of its heading | what is reached with the keyboard is in sight |
| the Edit button's room in the server's page | the bar stands where the server's page has it: the two views went 62px to the left when the button came |
| `container-type: normal` in a cell | the cell has the room its source leaves: it had half of the table |
| `clear: both` | the map begins under the contents |
| the round of 24px over a small dot | each dot takes a press in a round of 24px |
| `max-height` of the window over a dot | each window is on the map, whole |
| the panning to a window that opens | the same, and under none of the buttons |
| Google's buttons giving way on a small map | under none of the buttons |
| the crowd, for all the places; the room for the window's edge | at first six places in ten are in sight, in the window |
| the dots, for the names to keep off | no name on a dot, a zoom farther out |
| the map following what is asked for | what is found only in another city; a filter of the table |
| the list going back to its first | asked anew from further down |
| `search` for tablesorter's `setFilters` | a filter pressed again is off, and five more |
| the day of the week, from what is open | open now, on a Saturday at six |
| what is asked for in the page's address | four checks of the address |
| the view kept for Back and a reload | loaded again, the map as it was left |
| `gm_authFailure` | a key that Google refuses |
| the event of a saved rating | it is another in the list, on the map, in the window and in the table |
| `update`, for the `updateAll` that has tablesorter forget its filters | a score asked for, and then the places nearby: both |
| the map's colours changing with the theme | light when the theme is changed |
| the look at how far a dot was dragged | dragged by a dot, the map opens no window |
| the wiki's font on the buttons it puts on Google's map | they are written as the rest of the page |
| `fullscreenControlOptions`; the room where that button is missing | the button for the places nearby, 10px beside Google's or from the edge |
| the map's edge, the buttons and the logo, for a name to keep off | no name cut or covered: at first, a zoom nearer, dragged, a dot over the logo |
| the names placed again when the map rests; when the buttons come | the same, dragged; and at first |
| the names of places out of sight kept out of sight | the same, a zoom nearer |
| the wiki's mark taken off Google's links | Google's logo and terms are without it |
| the colours of Google's buttons turned round | the dark theme |
| the field's own button hidden while it is empty | the field to look in says so whole, on the smallest phone |
| how many are in sight, for the size of the dots | four in sight have large ones |
| the room for the buttons at a map's right | with all forty in sight, none is under a button |
| what is between the buttons letting a press through | at the end of their second line a press is not theirs |
| a window's room at the top, as high as the buttons there; at the right | a window opened from each corner is under none of them |
| the look at whether a row's focus is seen | the dot of the row the keyboard is at is larger, and no other |
| the look at whether a table is in sight, before it is said to fit | the table scrolls in its own box, at once: until the browser had told its size the page was as wide as the table |
| the home, for where a map opens; its zoom, farther out or nearer; the nearest first; one or six for the three at least; the room for the buttons | the home and the two nearest in sight, as near as the streets have names |
| the look elsewhere for what is asked for | with the map asked for after the table |
| the home's turn on the map; its place in the list; its sign, when places are rated | a house over all the other dots, and the last in the list |
| the way back, kept with the view | with that taken off after a reload, back round its home |
| the look at whether the view to keep is the one the map opened with | loaded again in a window turned on its side, it opens as a new one does |
| the reader's hand, before the view is kept | moved where it had gone, and loaded again, it stays |
| the look at whether a map that has come to rest was moved | with what was asked for taken off, back round its home |

Ten of them got away at first -- the crowd, the names on dots, Google's buttons giving way, the day
of the week, the logo, the buttons that come late, the field, how many are in sight, the look
elsewhere and the home's place in the list -- and the checks that find them now were written for that.

The last line of the table was found by the harness itself, with nothing taken out: now and then, and
19 times of 84 when that alone was done again and again, the map stayed where it had gone for what was
asked for after that was taken off. A map can say twice that it has come to rest and be moved once,
and the second time was taken for the reader's own hand.
