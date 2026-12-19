# Font Awesome harness

Draws every Font Awesome icon the engine uses -- the list `npm run vendor` writes to
`public/vendor/font-awesome/used.json`, from `scripts/lib/font-awesome-icons.mjs` -- by its
classes, with `all.min.css` and then `used.css` linked as `_baseSkeleton.scala.html` links them,
and checks:

- the small fonts (`webfonts/*.used.woff2`) drew them, and none of the full fonts was fetched;
- each glyph of each small font has ink and measures as the full font's does at 48px -- its
  advance and how far its ink reaches each way. The full fonts are loaded under names of their own
  for this, after the first check. Each measure may differ by a pixel: pixels were compared at
  first, and on Linux plus and minus did not match the full font's while Windows drew them alike,
  and measured, the plus reached 2px below the baseline against 1px. Another glyph, or none,
  differs by far more;
- an icon the engine does not use (`fa-anchor`) still draws, from the full solid font, which the
  page fetches for it: what an author's own `<i class="fa-...">` gets.

Why it exists. Until 2026-12-19 every page took the whole solid font, 156kB, for some 90 of its
1,400 icons -- a third of a first visit on a phone. The small fonts hold just the engine's icons
and are put in front of the full ones by `unicode-range`, so nothing that worked stops working.
`scripts/README.md`, «Vendored page assets», says how they are made; `test/font-awesome.test.mjs`
says, without a browser, when the source uses an icon they lack.

## Running it

`npm run harnesses font-awesome`, or serve the repository root (`python -m http.server 9998`) and
open <http://localhost:9998/test/manual/font-awesome/>. It ends in `PASS — N checks` or
`FAIL — n of N`. No server, no login.

## Trusting it

With `used.css` emptied, as before 2026-12-19, it says `FAIL — 1 of 6`: the icons came from
`fa-brands-400.woff2`, `fa-regular-400.woff2` and `fa-solid-900.woff2`. Put the file back with
`git checkout` (or `npm run vendor`) afterwards.
