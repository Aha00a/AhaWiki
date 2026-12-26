# Scripts

`lib/ahawiki.net.mjs` holds what the two wiki scripts both need — where the wiki is, where the
local page copies live, and how a page name becomes a filename.

`lib/ahamark.mjs` holds what every script reading AhaMark links needs: the link pattern, and the
mask for what the renderer takes out of the text before it looks for one. Both had been copied
into four files, and the copies had drifted — three masked macros with `\[\[[^\]]*\]\]`, which
stops at the first `]`, so `[[Include(["Aws EC2"])]]` was not masked at all and the link inside
it counted as real. A test caught it. Anything in that file is a claim about
`app/logics/wikis/`; change it only alongside that code.

`lib/wiki-api.mjs` is how a script asks a wiki through its API -- the bearer key, JSON in and out, and
what came back whatever the status -- and what the five that rewrite pages share besides: `--apply`
and `--comment="..."`, the refusal to start without a key, and the report at the end with its exit
status. `lib/started-directly.mjs` tells a script run by hand from one a test imports. Until
2026-12-27 the request was written out in seven scripts and that question in nine, in three ways. The
five are one-offs, each begun from the one before, and the next one can begin here. What each does with
a page is its own and was left so: they stop, skip and report at different places, for reasons their
sections below give.

`lib/headless-chrome.mjs` holds what the scripts that open pages in Chrome all need: finding
Chrome, starting it with a profile of its own, talking to it over the DevTools protocol, and the
list of a site's pages. It was the first half of `browser-sweep.mjs` until
`compare-stylesheets.mjs` needed the same lines; `harnesses.mjs` is the third to use it.

A Chrome that does not come up in fifteen seconds is killed and started once more, with a new
profile, since 2026-12-25. Twice that month the CI job `harnesses` failed with «Chrome did not open
a DevTools port» and no harness opened, and the next run passed. The first failure is still
printed: were it to come on every run, the fault is something else and a second go only hides it.
Waiting longer was not chosen -- a Chrome normally takes a second or so, and one that has hung stays
hung. Only the start is tried again; a harness that fails is not.

The profile, a folder of some 24MB, is made in `ahawiki-headless-chrome` of the temp folder, and is
removed when its Chrome has ended. A script may end sooner, or be cut off: then the next one that
starts removes it, knowing by the process number its name begins with that the script is gone, or the
one after that when the Chrome is still ending. Until 2026-12-27 a profile was given one try, half a
second after its Chrome was told to end. On a busy computer, at the lowest priority, a Chrome took 7
to 33 seconds to end; every such try failed and said nothing, and in a day and a half 554 profiles
came to 12.5GB. Waiting for it was not chosen: it is half a minute at the end of a script, and does
nothing for one cut off.

`lib/stylesheet-comparison.mjs` is what `compare-stylesheets.mjs` measures in a page and how it
reads two measurements of one. It is apart from the script so that the reading — which page is
worse, what the exit status is — runs in `npm test` without a browser.

`lib/harness-result.mjs` is how `harnesses.mjs` reads what a harness page printed: passing,
failing, or not done. Apart from the script for the same reason.

`lib/click-sweep.mjs` is what `click-sweep.mjs` asks of a page and how it reads the answers:
what lies over what, what a phone gets wrong, on how many pages, and whether the run was clean.
Apart from the script for the same reason again.

`lib/in-page.mjs` is how a script hands a page a function to run: its source, with its
arguments. It was part of `lib/stylesheet-comparison.mjs` until `click-sweep.mjs` needed it too.

`lib/in-place-of-site.mjs` has a site's pages drawn with something else in place of part of it: this
checkout's scripts and stylesheets, or an instance that is up and has not been handed the site. It was
`click-sweep.mjs`'s own until `screenshots.mjs` needed it too, which takes the pictures in
`public/img/screenshots/`; the README there says when and how.

## Front-end admin build

`app/assets/js/admin.jsx` is bundled to `public/js/babel/admin.js`. The packages it imports —
React, Mantine, mantine-datatable, recharts, react-router-dom, dayjs — are built separately into
`public/js/babel/vendor/`, one file per package plus shared chunks, and the admin template's
import map points each bare import at its file there.

### One-time build

```bash
npm install
npm run admin:build
```

### Auto rebuild (watch mode)

```bash
npm run admin:watch
```

### Vendor bundle, after raising a package version

```bash
npm run admin:vendor
```

This is a Node.js + esbuild flow (`scripts/admin.mjs`); Bun and TypeScript are not required.

Both bundles are committed. Commit `admin.js` with the `.jsx` change and `vendor/` with the
`package.json` change; CI (`.github/workflows/ci.yml`) rebuilds both and fails when either differs
from what is committed. They are two bundles because of that: `admin.js` changes with every admin
change and is small, `vendor/` changes only with a version and is ten times larger, and one bundle
would put the large part into the history every time.

Until 2026-10-31 the import map named esm.sh addresses that esm.sh builds on request. That day
esm.sh ran out of disk and answered 503, and the admin screen of every site stayed on its loading
message with nothing of ours changed. `test/manual/admin-vendor/` shows the bundle standing alone.
The vendor entries spell out each package's exports by name (read by importing the package in
Node at build time) because React is CommonJS: `export *` would leave its names to run time and
the browser would stop at the first `import {createContext} from "react"`.

## Vendored page assets

`vendor.mjs` copies the third-party files the wiki's pages load — jQuery and its plugins,
MathJax, d3, Sortable, echarts, dayjs, mermaid, CodeMirror, diff2html, Font Awesome, Pretendard —
from `node_modules` into `public/vendor/`, and the templates name them through `PublicAsset.url`.

```bash
npm run vendor
```

Until 2026-10-31 every page loaded these from cdnjs, jsdelivr and unpkg, and MathJax's combined
configuration fetched one more file from cdn.mathjax.org on every view. The admin screen had the
same shape with esm.sh and stopped for a day when esm.sh ran out of disk (above); the pages were
one incident away from the same. Now the only addresses a page goes off this host for are
Google's services (Maps, reCAPTCHA on the edit page) and profile pictures; AdSense was one until
2026-12-19, Google Fonts until 2026-12-20.

Rules of the copy:

 * The manifest in `vendor.mjs` is the one list of what is copied from where. Versions come
   from `package.json`. Raise a version there and run the script; the result is committed, the script
   empties the directory first, and CI rebuilds it and fails on any difference.
 * It is a copy, not a bundle. These are classic scripts with globals, and MathJax fetches
   extensions and fonts at run time, so those trees are kept as they ship (the SVG fonts and
   outputs are not copied). The admin UI's packages are ESM and
   are bundled instead (`admin.mjs --vendor`).
 * `jquery.form` 3.51 is not on npm (3.50.0, then 4.x). The script downloads that one file from
   cdnjs and refuses it unless its SHA-256 matches the digest the template carried as `integrity`
   since SRI was added, so the bytes are the ones the pages always ran.
 * CodeMirror 5 ships no minified build; the script minifies it with esbuild.
 * MathJax's speech engine is not copied, and the settings that would take it from jsdelivr are
   off in `_baseSkeleton.scala.html`, which also states where MathJax and its fonts live: left
   to itself it would take the fonts from jsdelivr too.
 * Mermaid is not on the skeleton's script list. `AhaWiki.Mermaid.js` fetches it when a page has
   a diagram, because 12.x is twice the size of 11.12 and few pages have one.
 * d3 and Sortable left the skeleton's list on 2026-12-18. `AhaWiki.D3CanvasControls.js` fetches d3
   for a graph and `AhaWiki.KanbanLoader.js` Sortable for a board, each by the address on its own
   tag. The two form plugins are named by the screens with a form. The wiki page Dev Page has why.
 * Pretendard and Ubuntu Mono, every page's two typefaces, and Nanum Gothic Coding, for the
   Korean in code that Ubuntu Mono has none of (since 2026-12-21), are built from their packages
   into `fonts/fonts.css` and `fonts/files/`, which both skeletons link before `less.css`: woff2
   slices, each with its `unicode-range`, with `font-display` changed to `optional`. Pretendard
   is the package's dynamic subset, ninety-two slices where the one-file build is 2 MB; the other
   two are Fontsource's packages of Google Fonts. A page fetches only the slices its text falls in.
   The same faces with `font-display: swap` go into `fonts/fonts.swap.css`, which the edit page
   links after `fonts.css` (since 2026-12-21: a syllable typed after the page was drawn stayed in
   the fallback, wiki page Dev Less, «글꼴»).
   None of it is a remote `@import` in the less: lessc inlines one, and what it inlined from
   Google until 2026-12-20 was one TrueType file per style with Latin-1 only.
 * Until 2026-12-20 the text was Noto Sans, with Hangul in whatever the device had, and only a
   `keynote` slide deck was in Pretendard: `InterpreterSlide` linked the stylesheet in front of
   one. The wiki page Dev Less, «글꼴», has the comparison the owner chose by, and why no
   character is taken out.
 * Font Awesome is one copy now, 6.5.2, for the pages and the admin UI alike. The admin UI's icon
   names are v5 names, which v6 keeps as aliases.
 * Beside each of its fonts the script writes a small one of just the icons the engine uses
   (`webfonts/*.used.woff2`), with `css/used.css`, which the templates link after `all.min.css`:
   a face declared later is tried first for the code points in its `unicode-range`, so a page that
   draws only those icons fetches only the small fonts, and any other icon -- an author's own
   `<i class="fa-...">` -- comes from the full font, fetched for the page that draws it. The solid
   font every page took was 156kB, for some 90 of its 1,400 icons; the small one is 8kB, and a
   first visit on a phone, measured on ahawiki.net's InterpreterTable, went from 506kB to 391kB
   (2026-12-19). Which icons, is read from
   the engine's source each time the script runs (`scripts/lib/font-awesome-icons.mjs`: every
   `fa-` name in `app/` and `public/js/`, through the package's metadata, aliases included,
   two names the admin screen builds at run time, and the code points stylesheets draw by), and
   made with the `subset-font` package, harfbuzz in wasm, the same bytes on every machine. So an
   icon added to the code makes CI's run of this differ from the tree, and `npm test`
   (`test/font-awesome.test.mjs`) says which. A stylesheet that draws an icon by its code point
   has to name "Font Awesome 6 Free": the older family names in `all.min.css` come from the full
   fonts. `test/manual/font-awesome/` draws every icon and compares it with the full font's.
 * These packages are in `package.json`, so Dependabot reports their advisories. Raising one is
   a change to the pages, not to this script. jQuery stops at 3.7.1: 4 removes more than this
   code was checked against, and `jquery.form` 3.51 has no release that claims to work on it.
 * One change from 1.12 to 3 was missed when the pages moved on 2026-11-01: `.innerHeight()`,
   `.outerHeight()`, `.width()` and the like answer `undefined` for an empty set where 1.12
   answered `null`. Arithmetic took `null` as 0 and takes `undefined` as NaN, so the editor's
   heights were never set and its preview grew to the full length of the page until 2026-11-12.
   Read a dimension of something that may be absent with `|| 0`.

`test/manual/vendor-assets/` loads the copied files in the skeleton's order with no server and
reports whether each library is there, whether MathJax typeset from the local tree, and whether
anything was fetched off the origin.

## Compiled stylesheets

`less.mjs` recompiles the stylesheets under `app/assets/` that the repository commits beside
their Less sources, with the `less` version `package.json` pins and the one command whose output
matches the committed files byte for byte (`lessc --source-map X.less X.css`, from `app/assets`;
the wiki page Dev Less has why no other option will do).

```bash
npm run less
```

`test/less.compiled.test.mjs` fails when a stylesheet is not listed, when one has a remote
`@import url()` -- lessc fetches it and bakes the response of the day into the output, which kept
`less.less` out of the list until its Google Fonts imports went on 2026-12-20 -- or when a
committed `.css`/`.css.map` differs from what its `.less` compiles to. That check exists because
the only guard before it was a measurement written on the wiki, and by the time it was written
down as a test two stylesheets had already drifted by hand.

## External asset check

`check-cdn-assets.mjs` fetches every external stylesheet, script, and importmap entry the
templates point at, and fails if any does not answer 200. It skips `public/js/babel/vendor/`,
which is third-party code served from here, not a reference to a CDN; `public/vendor/` is outside
the directories it reads for the same reason.

```bash
npm run check:cdn
```

Run it after changing a pinned version. It is not part of `npm test` — it needs the network.

A 404 stylesheet is silent, which is why this exists: the admin UI pointed at
`mantine-datatable@9.2.2/styles.css`, the package ships that file under `dist/`, and every
admin table rendered unstyled for as long as the link was wrong. The most visible symptom was
the "no records" overlay drawn across real rows, because the rule that hides it lives in the
file that never arrived.

URLs still holding a template placeholder (`https://${host}/...`) are skipped — the server
fills those in and there is nothing to fetch.

## Comparing two instances

`compare-instances.sh` renders every page of a site on two instances and reports what
differs: the check between the canary of a deploy and the instance still on the old code.
Production runs one instance, so the second is up only while a canary deploy
(`AHAWIKI_CANARY=1`) has left it there. Where it sits in a deploy is on the wiki page
`Dev Deploying`; what it sets aside before
comparing, why, and how to read the report are in the script's header.

```bash
AHAWIKI_DEPLOY_HOST=<ssh host> bash scripts/compare-instances.sh 10000 10001            # ahawiki.net
AHAWIKI_DEPLOY_HOST=<ssh host> bash scripts/compare-instances.sh 10000 10001 <site>
AHAWIKI_DEPLOY_HOST=<ssh host> bash scripts/compare-instances.sh 10000 10001 <site> paths.txt   # those paths only
```

Exit status 0 when nothing changed, 1 when something did, 2 when there is nothing to compare —
it refuses two instances running the same release. A page that differs only in the version its
stylesheets and scripts are linked by (`?v=`) is counted apart and does not make it 1, and the
assets whose version moved are listed once; since 2026-12-21 (the header says why). What differs in
anything else is looked at a second time before it counts: the comparison's own views have some
pages calculated anew. It needs `ssh` to the server and `node` locally.

With a paths file, since 2026-12-25, it compares the paths in it and no others: one to a line
(`/w/FrontPage`), as the sweeps below take them, written as an address bar copies them. That is
for a site too large to compare whole while a canary waits — aha00a.com, some four thousand pages
in December 2026, took forty minutes — and for the pages no list of saved pages has, the ones the engine makes up from a
schema term (`/w/schema:Movie:countryOfOrigin:KR`), which the whole-site comparison never asks
for. A line with a space or an unescaped letter is refused before anything is asked, exit 2: both
instances answer it 400 alike, which would read as «same». For the same reason a path the old
instance does not answer with 200 is listed apart in the report, with or without a paths file;
the exit status is as before.

`test/compare-instances.test.mjs` runs the script against two servers on this machine, with
stand-ins for `ssh`, `sudo`, `systemctl` and `sleep` — the first test the script has had.

## Opening every page in a browser

`browser-sweep.mjs` opens every page of a site in headless Chrome and lists, page by page, the
uncaught exceptions, `console.error` calls, responses of 400 and over, and failed requests. It
sees what the comparison above cannot — that compares the HTML the server sends, not what the
browser does with it. Why it was written is in its header.

Since 2026-12-26 it also lists each link to a page of the wiki that is not spelt as a page's one
address is (wiki page Dev Page, «페이지명과 URL»), with how it should be. A test keeps the sources
from spelling an address by themselves; this sees what they came to, the links a script writes
among them. On 2026-12-25 that was asked of 4,554 pages by a script written for the day, which
read the HTML only: a table of the admin screens went round the rule, and was found by opening it.

```bash
node scripts/browser-sweep.mjs https://ahawiki.net              # every page the site lists
node scripts/browser-sweep.mjs https://ahawiki.net paths.txt    # one path per line
```

It draws the pages in the wiki's fonts, as the stylesheet comparison below does, and for
the same reason. Exit status 0 when every page was clean, 1 when any was not, 2 when it could not
run. It needs Chrome (`CHROME`, or the usual install path) and Node 22 or later for the built-in `WebSocket`.
It opens pages back to back, which is what the bot detection bans — run it from an address the
wiki whitelists.

A site of thousands of pages is quicker split into path files and run a few at a time, each
writing its own report. Four Chromes at once kept a desktop machine busy but working; six
starved it, and pages it had no time for came out as slow. That is the second thing to know
when reading a report from parallel runs: a page reported only as slow — no load event in 20s,
or a navigation not answered in 30s — has not been shown to be slow until it is opened again on
its own, and its requests looked up in the server's access log. On aha00a.com in 2026-10 every
one of them was the machine running the sweep, or an advertising frame holding the load event —
never the server.

What the whole of ahawiki.net, whohow.net and aha00a.com (3,823 pages) gave on 2026-10-03/04:
no uncaught exception and no `console.error` anywhere, and every one of the 33,384 requests the
server took answered within five seconds, none with a 5xx.

On 2026-12-01, after the day's changes to the page scripts, ahawiki.net (137 pages) and
aha00a.com (3,983, in four parts at once) again had no uncaught exception, no `console.error`
and no 5xx. What aha00a.com did report was two things from outside: Google's maps embedded in
105 pages, and one Wikipedia logo -- the first and third bullets below.

On 2026-12-21, after three weeks of changes to the page scripts and the fonts, the 4,081 pages
aha00a.com lists (the 295 changed in the two days before first, the rest in four parts at once)
again had no uncaught exception, no `console.error` and no failed request. The 143 pages it
reported were private ones, 403 to a browser that is not logged in. The `schema:` pages the
engine makes up are not in that list and were not opened.

A cheaper check — collect the image and link addresses out of every page's source through the
API and fetch each one — flags things that are fine in a browser: example addresses written in
a document, Google Docs iframes, source links, `http` addresses the browser upgrades to `https`,
code samples. Nor does the sweep see inside an iframe (embedded Facebook posts). Call a link dead
only after a browser has failed to open it too. What such checks keep running into:

 * Google's maps, embedded in a page, write a report-only CSP note to the console and send a
   report to `csp.withgoogle.com`, which Chrome refuses (`ERR_BLOCKED_BY_ORB`). The sweep lists
   both as problems; they are Google's, and the map is drawn.
 * A direct `upload.wikimedia.org` address does not follow a file rename, and English
   Wikipedia's non-free files (posters, title cards, logos) are deleted when a newer one
   replaces them. For a page's image, use a free file on Commons — Wikidata's logo (P154) —
   unless the site says otherwise: aha00a.com's `SchemaConvention` takes the infobox's file.
 * A file moved from English Wikipedia to Commons keeps its name and its `a/a9`-style folder,
   but its address changes `/wikipedia/en/` for `/wikipedia/commons/`, and the old one answers
   404 -- which Chrome reports for an `<img>` as `ERR_BLOCKED_BY_ORB`. aha00a.com's TikTok logo
   did that, and showed broken on every date page that draws the page's picture; changing the
   one segment mended them all (2026-12-01).
 * `<video>` has no `referrerpolicy`. A video that is served only without a Referer loads inside
   a `srcdoc` iframe whose document carries `<meta name='referrer' content='no-referrer'>`.
 * archive.ph times out from some networks; from the server it answers with a 302 to
   archive.li and then 200. Such a link is not dead.

## Drawing every page with a changed stylesheet

`compare-stylesheets.mjs` draws each page of a site twice in headless Chrome — as the site
serves it, then with this checkout's stylesheets in place of the site's — and reports, page by
page, what that moves. It is for a rule every page inherits: a harness under `test/manual/`
holds the text someone thought of, and the pages of a wiki hold the rest. Why it was written is
in its header; why it is built the way it is, on the wiki page `Dev Less`.

```bash
node scripts/compare-stylesheets.mjs https://ahawiki.net              # every page the site lists
node scripts/compare-stylesheets.mjs https://ahawiki.net paths.txt    # one path per line
node scripts/compare-stylesheets.mjs https://ahawiki.net --phone      # in a phone 390px wide; --phone=360 for another width
node scripts/compare-stylesheets.mjs https://ahawiki.net paths.txt --shots=<dir>   # and pictures of what changed
```

Run it before the deploy, after `npm run less`. It replaces every stylesheet a page links that
is also a `.css` file in `app/assets/` and is not the text the site serves already, so once the
change is deployed there is nothing left to compare — and it says so and stops, with status 2,
rather than report that nothing moved. The same happens when a `.less` file was edited and not
compiled. `--assets=<dir>` takes the stylesheets from another directory: with
`git show <commit>:app/assets/wiki.css` written to `<dir>/wiki.css`, the run shows what going
back to that commit's stylesheet would move.

The pages are drawn in the wiki's fonts: their `fonts.css` is answered with its faces blocking
instead of optional (`scripts/lib/wiki-fonts.mjs`, which says why, and which the two sweeps and the
harness runner use too). Until 2026-12-21 a run drew its first pages in the machine's fallback
fonts and the later ones in the web fonts, from the cache, and a font that only the swapped-in
stylesheet needed was never used: a paragraph swapped into Nanum Gothic Coding was measured in
Batang. Numbers from runs before that day mix the two.

Each page comes out as one of five:

 * `same` — both drawings measure alike.
 * `moved` — something changed and nothing got worse: the page's height, how many words are
   drawn on two lines, the width of its tables, or one of the things below getting better.
   This is what a change is usually for, and the script does not judge it.
 * `WORSE` — the page sticks out further than it did, or its height changed by more than a
   fifth. Sticking out is any of: the page wider than its window, more elements past the right
   edge of the wiki content, more tables wider than the box they are in, a page of a Paper
   document newly or further past its footer.
 * `UNSURE` — it moved, and measured a third time, with the site's own stylesheets back in
   place, it did not measure as it had at first. So it was not the stylesheet that moved it: the
   page changes by itself, or was not done when it was first measured, which is what a computer
   busy with something else makes of most pages. It is counted as unsteady, in none of the
   totals, and the run is not clean. Run it again with nothing else running — a run beside two
   other browser jobs once called 98 of 137 pages moved, and alone the same pages had not.
 * `FAILED` — it could not be measured. A page that does not answer 200 is one of these, so a
   run the wiki has banned does not come out as a site where nothing moved.

Exit status 0 when no page is worse, 1 when one is, or one could not be measured or was
unsteady, 2 when it could not run. The summary at the end gives the totals and names the pages that grew or shrank
most. Read that list even when the status is 0, and look at its first pages — put their paths
in a file and run again with `--shots`, which saves each changed page as two pictures, before
and after (of a very long page, the top).

A desktop run and a phone run are two measurements, and a change is not checked until both are
done: the regression this was written for existed only on the phone. It needs what the sweep
above needs — Chrome and Node 22 — and the same warning holds, because it opens pages back to
back: run it from an address the wiki whitelists. It opens them logged out, so it sees no page
that needs a login, nothing a page draws only after a click, and nothing of print.

The origin can also be a static server on this machine and the paths the harness pages under
`test/manual/`, which link the same stylesheets under the same names; that is how the Paper
measurement was tried, on `test/manual/paper-contract/`.

What it gave on 2026-11-26 against the 136 pages ahawiki.net lists: with the checkout's own
`wiki.css` under a different text — a comment appended — every page came out `same` at 1280px,
so putting a `<style>` where the `<link>` was moves nothing by itself. With the regression put
back (the `overflow-wrap: normal` lines of `code` and `pre` taken out), at 390px three pages
came out `WORSE` — 121.0%, 47.4% and 22.3% taller — six `moved` and 127 `same`. Nothing stuck
out further on any of them. Two of the six that moved had grown 17.1% and 12.5%: under the
fifth, and at the top of the list of pages that grew. That is why the list is to be read.

## Asking every page what a click would land on

`click-sweep.mjs` opens each page of a site in headless Chrome and asks, of everything in the
article that is there to be pressed, whether it is the thing on top where it is drawn: the links
inside the blocks the engine wraps, the links in the boxes that float in the article (the
contents, a `#!Schema` box, a date box, the line of who wrote the page), and every button, a
block's Edit and Copy and those over a graph or one of Google's maps. (Until 2026-12-26 of the
buttons it asked the first two only, and passed a map whose button lay wholly under a link on a
phone.) Not the dots of a map: on one of a whole country they lie on one another, and the list
beside it has each place once. It brings each map of a page into sight first, since a map is
drawn only when it comes near the window.
A thing that cannot be pressed looks like one that can, so nothing above finds it:
the comparison of two instances sees the HTML, `browser-sweep.mjs` what the browser complains
of, `compare-stylesheets.mjs` where things are. Why it was written is in its header; what makes
a block lie over a box, and what was done about it, on the wiki page `Dev Page`. Like the
comparison above, it draws the pages in the wiki's fonts, waiting for them before it asks.

```bash
node scripts/click-sweep.mjs https://ahawiki.net                  # every page the site lists
node scripts/click-sweep.mjs https://ahawiki.net paths.txt        # one path per line
node scripts/click-sweep.mjs https://aha00a.com start.txt --follow=/w/schema: --limit=300
node scripts/click-sweep.mjs https://ahawiki.net --through=18000  # an instance behind a tunnel
node scripts/click-sweep.mjs https://ahawiki.net --checkout        # with this checkout's js and css
node scripts/click-sweep.mjs https://ahawiki.net --phone           # in a window 360px wide
node scripts/click-sweep.mjs https://ahawiki.net --phone --measure # and what a phone gets wrong
```

Exit status 0 when everything asked can be pressed, 1 when something cannot or a page could not
be asked, 2 when it could not run -- or asked nothing: a run in which every page answered 403 has
not found the site clean. It needs what `browser-sweep.mjs` needs, and the same warning holds
about the address it runs from.

Run it before deploying a change to what lies over what in a page: `position`, `float`,
`z-index`, `overflow` or `pointer-events` in a stylesheet, or what `js.js` does to a block.

 * `--follow=<prefix>` also asks the pages those link to whose path begins with the prefix, and
   the ones these link to in turn, up to `--limit` of them (200). It is for the pages the engine
   makes up: one for every schema.org term, and for each property and value in use
   (`schema:Movie`, `schema:actor`, `schema:Movie:countryOfOrigin:KR`). The site's list holds
   saved pages only, so a sweep of that list never opened them -- and the dead links of
   2026-12-19 were all on such pages. A paths file holding `/w/schema:Schema` is where to start.
 * `--through=<port>` asks `127.0.0.1:<port>` for the site's pages, under the site's own name:
   for an instance that is up and has not been handed the site, which is what a canary deploy
   leaves waiting (wiki page `Dev Deploying`). The browser is told it is on the site, so the
   stylesheets, scripts and API calls of a page come from that instance too. The list of pages
   is still the site's own; give a paths file for pages only the new release has.
 * The question is `test/manual/lib/floating-box.js`, the file the harnesses `contents-float`,
   `table-sticky` and `block-buttons` ask by -- one file, so a harness and the sweep cannot come
   to mean different things by «on top». It brings the thing to the middle of what it is in first,
   sideways too: a wide table scrolls under a first column that stays, and a cell brought only to
   the nearest edge lay under that column -- the first run over all of aha00a.com called two links
   of PlayFramework dead for that. And each line of a link is brought into sight by itself: a link
   that wraps in a wide cell has its end on one line and its start on the next, and when the two
   are further apart than the box is wide, the middle of the whole is between them and neither is
   in sight -- MacroInclude's, at a phone's width. It asks at three points along each line a thing is drawn on,
   and the thing passes when it is on top at any of them. Asked at the middle of its first line
   alone, a link was called dead whose first line ends under its block's Edit button, or under
   the corner a code block keeps for its buttons, though the rest of it takes a click. That it
   is partly hidden is for the eye to mind, and not what this is for.
 * `--checkout` answers the page's requests for what `/public/` serves -- the scripts, and the
   stylesheets `app/assets` compiles -- with this checkout's files, and leaves the rest to the
   site: the page itself, pictures, the API. It is how a change to `js.js` or a `.less` is asked
   of every page before it is deployed, without a canary holding the deploy lock meanwhile; with
   `--through` as well, the pages come through the tunnel and are not counted by the bot
   detection. Run `npm run less` first: it is the compiled `.css` that is served. It was seen to
   serve them: `ce385fdb`'s `js.js` put in place, AhaTracTable on aha00a.com was reported with
   the second Copy button that the site, mended, no longer shows.
 * `--phone` (or `--phone=320`) asks in a window as wide as a phone's -- Chrome makes no
   window narrower than about 500px, so the page is told it is on one. The boxes do not float
   there, but a heading's Edit button follows the title's last word, a table's columns are laid
   out anew, and a block's buttons may come to lie on each other.
 * `--measure`, with `--phone`, also asks what a phone gets wrong, by the rules wiki page
   `Dev Less` keeps under «휴대폰에서 지키는 것»: a page wider than the window, and what sticks
   out of it; a field whose text is under 16px, which iOS zooms the page in on; a button or field
   that takes a press under 24px high where a press beside it goes to something else to be
   pressed. A press that goes to nothing pressable passes, as WCAG 2.2's spacing exception has it,
   and so does one that goes to what the button is part of: a schema box's heading folds the box
   as the fold button in it does. Not asked: a button or field that, brought into view, is still
   under something that stays put while its box scrolls sideways -- the filter input of a column
   a sorted table's first column passes over. It is pressed when it comes out from under it. Until
   2026-12-20 it was asked, and eight such filter inputs on four ahawiki.net pages were told as
   too small, all of them clear of anything when in view. These fail the run. Told as well, and failing nothing: the text
   drawn under 12px, which no rule forbids yet, and what a first visit receives before anything
   is scrolled -- the cache is off, so every page is a first visit, and what came from other sites
   is told apart. Measure the bytes against the site itself: with `--through` or `--checkout`
   what this script answers in the browser's place goes uncompressed, and the same pages of
   aha00a.com came to 850kB and more through a tunnel. How high a button takes a press is asked by `floating-box.js` too, by the
   function the harness `phone-layout` asks by. It was written on 2026-12-19, after a survey of
   242 pages at 360px by a script that was never kept: the survey found what the rules mend, and
   the next survey would have had to be written again.
 * Not asked: a thing that is not drawn, and one scrolled out of a box that scrolls sideways --
   the far columns of a wide table. Not seen at all: a page that needs a login, and what a page
   draws only after a click.
 * A page is asked a second and a half after it has loaded (`SWEEP_SETTLE_MS`). What a third
   party's script does to it later is not seen: an embedded tweet is drawn when its site's
   script gets round to it, and the same page was reported in one run and passed in the next.
   For pages that hold such a thing, give them the time -- `SWEEP_SETTLE_MS=6000` found the six
   of 2026-12-19, every time.
 * The same fault is usually on many pages, so the report ends with each told once: what lies
   over what, how many times, and on which pages. An element is named there without its id and
   without the classes that are its own alone, or two pages' faults would not add up.

It was seen to find what it is for. Served the pages of `contents-float` and `table-sticky`
with the stylesheets of the day before the faults were mended, it reported 62 of the 102 links
of their contents boxes, each with the board, deck, table or paragraph lying over it; with the
mended stylesheets, none. And its first run over ahawiki.net found one thing nobody had seen:
the Edit button of a `keynote` deck, drawn at the top left corner of the page, under the bar.
`js.js` placed a block's button by the block's first element as the page loaded, and that deck's
is the `<link>` to its font, which is drawn nowhere. The same day a sample of aha00a.com found the
button of an embedded tweet there too, for another reason and with more to it: the tweet's script
replaces the element the button went by, and the one it puts in had never been given pointer
events back, so nothing in the tweet could be pressed either. Both mended that day (wiki page
`Dev Editor`, «블록 단추와 휴대폰»).

The first run over all 4,016 pages of aha00a.com -- three at once, through a tunnel to the
instance, about an hour at idle priority -- asked some 106,000 links and 11,500 buttons and
reported eight pages. Two links of PlayFramework, which were the question's fault: brought to the
nearest edge of a wide table, under its first column (see the bullets above). And Edit buttons of
blocks that draw nothing -- a `#!Comment`, a `#!html` block that only closes one table cell and
opens the next -- lying on other buttons or on the line of who wrote the page, and a second Copy
button on code that has its own: mended in `js.js` the same day, and kept by
`test/manual/block-buttons/`.

## Running every browser harness

`harnesses.mjs` opens every harness under `test/manual/` in headless Chrome, waits for each to
print its result, and says which passed. A harness finds nothing unless it is opened, and each
used to be opened by hand, by whoever remembered that the code it stands over had changed. Why
it was written is in its header.

```bash
npm run harnesses                                 # every harness; about a minute
npm run harnesses -- graph-hud slide-notes        # these
npm run harnesses -- "graph-hud?theme=dark"       # one, with what its page takes after a ?
npm run harnesses -- --lines editor-grid          # and every line it printed
npm run harnesses -- --width=1920 slide-layout    # in a window that wide; 1280 by default
```

Run it before a deploy that changes what a page draws or what it does with a key or a click.
Exit status 0 when every harness passed, 1 when one failed or printed nothing, 2 when it could
not run. It needs Chrome and Node 22, as the sweep does, and nothing started first: it serves
the repository root itself, to this machine only, on a port of its own.

It prints one line a harness — the harness's own last line where it has one — and, under one
that did not pass, the checks that failed, what the page threw, what it asked for and did not
get, and what it said in a dialog.

What it decides, that a person reading a page does not have to:

 * **When a page is done.** When it has printed a last line that sums up (`PASS — 17 checks`),
   and that has stood half a second — six when it says `FAIL`, because a page that reports every
   second says so until what it waits for has come. One that prints no last line in ninety seconds
   has failed, whatever its checks said. Three pages never stop reporting and are read after a set
   time; the script names them. Until 2026-12-26 a page that was quiet for two and a half seconds
   was read as done without that line. So `map-layout`, being written anew that day, passed with a
   part of its checks not run: it was waiting for a page that never came up, and would have said
   so ten seconds later.
 * **The page has the focus**, as the one in front of a reader has. Headless, Chrome gives a page
   none on Windows and gives it on CI's Linux. So on 2026-12-26 `map-layout` passed on the one and
   failed on the other, and the other was right: a place's window, closed, gave its row the focus,
   and that left its dot as large as one pointed at, for every reader with a mouse.
 * **A page that threw has failed**, whatever its checks said. One that threw has not run all of
   them.
 * **A dialog is accepted.** A page with one open answers nothing, and the editor's scripts open
   an `alert()` when no server answers them.
 * **Real time, and windows allowed.** `slide-notes` opens a second window, and the two do not
   hear each other under `--virtual-time-budget`.

A new harness is run without being named anywhere. It is a directory under `test/manual/` with
an `index.html` that prints lines starting `PASS` or `FAIL` into an element with the id
`result`, and under them one that sums up; `test/manual/lib/last-line.js` writes that for a page
that prints them all at once. `test/harnesses.result.test.mjs` holds each existing page's way of
printing, and fails when a page has no element the script reads or no last line.

What it does not do:

 * **Look.** Every harness's README says what its checks cannot see, and a picture is still the
   only way to see it.
 * **More window sizes than one.** `graph-hud` and `kanban-board` bring their own phones.
   `slide-layout` asks to be run at more widths than one, which is what `--width` is for.

CI runs it on every push and pull request, as a job of its own beside the specs and the node
tests (`.github/workflows/ci.yml`). What that took, the day it was added:

 * **A Korean font.** The pages measure text, and the widths of words are the font's. A runner
   has no Korean font, and Korean drawn as empty boxes is not as wide as Korean: as the runner
   comes, `paper-contract` fails one check — the label that takes two lines takes one — and
   `word-break` another, a date drawn on two lines. With `fonts-noto-cjk` installed all thirteen
   pass. That was no accident of two fonts agreeing: the machine these harnesses were written on
   drew Korean in Noto Sans KR, which it has installed, and the runner's package is the same
   letters. A machine that has neither will get other numbers, and has not been tried.
   Since 2026-12-20 the pages name Pretendard first, from the repository. A harness is a page's
   first load, which does not use an optional font (wiki page Dev Less «글꼴»), so the first run
   drew the harnesses in Pretendard here, where it is installed, and in the runner's own
   system-ui there, and two checks of where a line breaks failed on the runner alone. The runner
   serves `fonts.css` with `font-display: block` now (`scripts/lib/wiki-fonts.mjs` says why), and every
   machine draws them in Pretendard. So since 2026-12-21 CI installs no font: on a trial branch,
   with `fc-list` counting no Korean, Japanese or Chinese font on the runner, all twenty-seven
   passed twice. The package had taken ten to twenty seconds a run, and twenty-one minutes once,
   when the mirror was slow. What the wiki's fonts do not draw — Hanja in the text, and in code
   all but the 435 Nanum Gothic Coding's slices hold — comes out as empty boxes on the runner;
   no harness has Hanja, and one that measures it needs `fonts-noto-cjk` back.
   Korean inside code is Nanum Gothic Coding from the repository since the same day, and
   `editor-font` measures it; until then it was the system's monospace, empty boxes here too.
 * **A check that failed one run in two.** `vendor-assets` asked dayjs to put ninety minutes
   into words and expected «2 hours». `humanize()` reads the clock twice, and when a millisecond
   passes between the two readings ninety minutes is a hair under an hour and a half, which
   comes out as «an hour». Twenty thousand tries on a developer's machine give both answers; one
   try a run had never met the other. It asks about two hours now.
 * **Nothing else.** No packages from npm, and no flag for Chrome: the script is Node's own
   modules, the pages load what the repository commits, and the runner's Chrome starts as it is.

Two things made a run's answer another than the code's, and are gone. The pages took their fonts
from Google, as production did, so a run cut off from that host measured another font: they come
from the repository since 2026-12-20. And a runner slow enough to hold a page quiet had it read
early, as passing on fewer checks, until 2026-12-26.

What its first run found, on 2026-11-26, in harnesses that had each been passing by hand:

 * **`admin-vendor` failed.** «Nothing fetched off this origin» met a font: the wiki's
   stylesheet takes Noto Sans from Google, and the admin page's loading message is drawn in it.
   That harness had been read with `--dump-dom`, which does not paint, so nothing had asked for
   the font. The check left the wiki's fonts out by name until 2026-12-20, when they came to be
   served from here.
 * **`editor-keys` and `editor-grid` threw on every run.** `edit.page.js` reads
   `AhaWiki.WikipediaToSchema` as soon as the page is ready, and neither harness loaded that
   script, as `edit.scala.html` does. Their checks passed all the same. Both load it now.
 * **`graph-glow` and `diff-long-lines` took d3 and diff2html from CDNs**, which the pages
   themselves stopped doing on 2026-10-31 — and diff2html at 3.4.52, where the page runs 3.4.56.
   Both use the copies under `public/vendor/` now.

## Wiki page sync

`sync.ahawiki.net.mjs` compares the **committed** copies under `docs/ahawiki.net/` against the
live wiki and uploads the ones where only the local side moved. It implements the procedure in
`AGENTS.md` under **AhaWikiDoc Sync**, which is where the rules and the reasoning live.

Set `AHAWIKI_API_KEY` first. Never write a key into this repository.

Report what is out of step, changing nothing:

```bash
npm run sync:ahawiki.net
```

Upload the pages the local side is ahead on. The comment is required — it lands in the page
history, so it should say what actually changed:

```bash
npm run sync:ahawiki.net -- --apply --major --comment="Dev Testing: record what the H2 schema misses"
```

Restrict to named pages by repeating `--only`.

Every upload says whether it is a minor edit, which decides whether the recent-changes list may
fold it away: `--minor` when the upload only keeps the wiki in step with a change made for
something else, `--major` when what it says is new to a reader. Exactly one is required; with
neither, or both, `--apply` saves nothing. `viaApi` already says a tool uploaded it either way.

There is no default since 2026-12-22 (owner's decision). Minor was the default from 2026-09-25,
and major before that; each was wrong the time it was forgotten, and a revision's flag cannot be
changed once it is saved. `editIsMinor` is the rule, and `test/ahawiki.sync.test.mjs` keeps it.

```bash
npm run sync:ahawiki.net -- --apply --minor --comment="fix a stale path" --only="Dev Testing"
npm run sync:ahawiki.net -- --apply --comment="AccessControl: the new permission model" --major
```

The classification is what decides whether a live page gets overwritten, so it is covered by
`test/ahawiki.sync.test.mjs` (part of `npm test`) against this repository's real git history.
That history is followed across renames (`git log --follow`): after a page is renamed here and
on the wiki, the wiki still holds content committed under the old file name, and without it the
page was reported diverged although no one had edited it.

Three outcomes need a person rather than a flag:

* **diverged** — the wiki holds content that was never committed here. The script will not
  overwrite it; what to do instead is in `AGENTS.md` under **AhaWikiDoc Sync**.
* **local only** — a file that is not a page on the wiki yet, or a page the owner deleted there.
  The report cannot tell them apart, so a page is created only when named:
  `--apply --comment="..." --create="MacroNew"`, repeatable, and refused if the wiki has that name.
* **wiki only** — a page with no local copy. `npm run download:ahawiki.net` pulls copies down.

## MCP server

`mcp.ahawiki.mjs` lets an agent search, read and — only when told to — write a wiki through its
API. The wiki's address comes from the environment, because this repository is public:

```bash
AHAWIKI_BASE_URL=https://<wiki host> AHAWIKI_API_KEY=<key> node scripts/mcp.ahawiki.mjs
```

It speaks MCP over stdio and has no dependencies (`lib/mcp.mjs` is the protocol half and knows
nothing of the wiki). It is read-only unless `AHAWIKI_MCP_WRITE=1`, which adds save, rename, delete and attachment upload. Why, and what each costs, is
the wiki page Dev Mcp. `test/mcp.ahawiki.test.mjs` is part of `npm test`.

## Wiki page download

`download.ahawiki.net.mjs` replaces everything under `docs/ahawiki.net/` with a fresh copy of
every page, plus a `manifest.json` describing the download.

```bash
npm run download:ahawiki.net
```

It scrapes `PageList` and reads pages with `?action=raw`, so it needs no key and sees only what
a logged-out visitor sees. It is a bulk refresh, not a sync — it overwrites local edits without
looking. Use the sync script for anything else.

**Two page names that differ only by case are one file here, and neither is written.** `Page.name`
is `utf8mb4_bin`, so the wiki can hold `TODO NewUserFlow` and `ToDo NewUserFlow` at once; Windows
and macOS cannot hold both files. This script empties the directory and writes every page
concurrently, so before the guard the two raced for one file, the loser was gone, and the manifest
still listed both as written — and *which* one lost depended on timing. It happened on 2026-09-09,
minutes after a rename created the second name. The colliding names are now named on the console
and in the manifest under `notWrittenFileNameCollision`, and `npm run sync:ahawiki.net` reports
them as **cannot be mirrored** rather than as diverged or wiki-only — both of which read as "run
the download", which is the thing that loses the page.

Only the whole group is skipped in the download; the sync is finer, and still reports whichever
of the pair the file actually holds as a normal page.

No page collides today — the four that did were deleted, see the ToDo section below — so both
guards are quiet. They are here for the next rename, not for a state anyone is living with.

## `writer` → `author` (done 2026-09-04)

`writer-to-author.mjs` was a one-off. Reviewing the hand-written Schema blocks against the
shipped schema.org vocabulary found `writer` on 137 pages — 112 films, 23 series, 2 comics — and
schema.org has no such property, nor a screenwriter one. `author` is what a film's writer gets.

It is kept because it says what was changed and how to check it, and because the same shape of
mistake will happen again: a property that reads like schema.org and is not.

```bash
WRITER_PAGES_FILE=pages.tsv node scripts/writer-to-author.mjs                    # report only
WRITER_PAGES_FILE=pages.tsv node scripts/writer-to-author.mjs --apply --comment="..."
```

`WRITER_PAGES_FILE` is a tsv of `site<TAB>page`, from
`SELECT DISTINCT site, page FROM CalculatedSchemaOrg WHERE prop = 'writer'`.

Two things it is careful about, both of which it got wrong first:

- It only rewrites a bare `writer<TAB>` field, never a `# Writer` comment holding the original.
- A page can hold several Schema blocks, so `author` and `writer` clash only inside **one** block.
  구르미 그린 달빛 types the novel as `Book` and the drama as `TVSeries`, each with its own person;
  comparing the whole page called that a clash. `test/writer-to-author.test.mjs` pins both.

Verify by reading the pages back rather than by querying `CalculatedSchemaOrg` — that table is
derived and lags behind the edit. After the run it still reported 121 pages holding `writer`
while every page had already been rewritten.

## Paired software classes (done 2026-09-05)

`add-paired-class.mjs` adds `SoftwareApplication` to a block typed `SoftwareSourceCode` that
carries an application property (`applicationCategory`, `softwareVersion`, `operatingSystem`),
and the reverse (`codeRepository`, `programmingLanguage`, `runtimePlatform`). A library is
source and a thing you use, and six pages already said so by naming both — the interpreter only
started reading the second name in `5fb88dd9`. This makes the rest agree.

```bash
PAIRED_PAGES_FILE=pages.tsv node scripts/add-paired-class.mjs                    # report only
PAIRED_PAGES_FILE=pages.tsv node scripts/add-paired-class.mjs --apply --comment="..."
```

It only ever **adds**, only the paired class, and only when that makes every property in the
block fit the vocabulary. A block it cannot settle that way is reported as `unresolved` and left
alone — `industry` on a Corporation, `duration` on a TVSeries, and anything outside the software
pair fall there.

**A copied line is not a reason to widen.** Graphviz and Homebrew give the program its own
`SoftwareApplication` block and the codebase a `SoftwareSourceCode` one, then repeat
`applicationCategory` in the second, identical down to the value. Adding the class there would
make the page declare the same application twice; the copy is what is wrong. Those come back as
`duplicate-of-sibling`, naming the line, and a person deletes it. Only a byte-identical line in a
sibling block that already declares the class counts — two different values are two facts, and
the block making the second one does need the class that defines the property.

The first run missed this and would have widened both. It was caught by three reviewers reading
each page independently, one per lens: what the subject is, what the author meant, what
schema.org practice is. Two lenses passed both pages; the one reading intent saw the sibling
block. That is the case for reading the page rather than only the property list.

`logo` is ignored when deciding. Its domain is Organization/Brand/Product, so it fits no software
class, but `InterpreterSchema.imageKeys` draws it as a picture on any block — a display
convention, not a claim about the type. Counting it held twelve library pages back for nothing.

The decision is pinned in `test/add-paired-class.test.mjs` against the shipped vocabulary.

## Auditing every page on every site

`audit.wiki.mjs` reports pages that render an error, or render something other than what was
written: a macro or block naming something the app does not register, a label written after a
space, `[CSharp C#]`, whose whole text names no page while its first word does — the words the
author meant, on a link to a page nobody will write — and a link that misses an existing page by
case or spacing.

That last one needs the whole site to see. `Page.name` is `utf8mb4_bin`, so `[PHP]` and the page
`Php` are two different names and always will be; the link renders as an invitation to write a page
that is already written. A red link is normal on a wiki, which is why this reports only the ones
that name a real page under another casing — 8 out of 6,500. What counts as missing is
`AhaMarkLink.toHtmlString`, and the exclusions in the script are its exclusions.

The tests under `test/` check the pages committed here. This checks all of them, including the
sites whose pages exist only on the wiki, so it needs a dump of the database rather than the API —
the API returns only what the key may read.

**What it finds on another user's site is reported, not repaired.** Repairs are made on the
owner's own sites, aha00a.com and ahawiki.net. The owner decided that on 2026-09-10, when the
sweep turned up a redirect pointing the other way round on one site, a bare `TODO` page on
another and an empty page on a third: each of those wikis keeps its own conventions, and a fix
by this repository's standard would be an edit to someone else's writing. Which site number is
whose is in the `Site` table; the script's `siteHost` map names some of them.

The one exception is the link grammar change below, which the owner ordered for every site. A
grammar change breaks every site's pages alike, and that repair keeps what each author meant
rather than applying this repository's conventions.

```bash
ssh <host> 'mysql --defaults-file=~/.my.rds.cnf -B -N -e "
  SELECT p.site, TO_BASE64(p.name), TO_BASE64(p.content)
  FROM Page p JOIN (SELECT site, name, MAX(revision) r FROM Page GROUP BY site, name) m
    ON m.site=p.site AND m.name=p.name AND m.r=p.revision"' > dump.tsv
node scripts/audit.wiki.mjs dump.tsv
```

**Match what the renderer sees, or the report is noise.** Backticks and `[[[blocks]]]` come out of
the text before macros and links are read, so a scan of the raw source calls every documented
example a broken one. The first run reported 236 suspect fragments and nine unregistered macros;
after mirroring that order, four and then one. The header lists the three false-positive classes
and why each happened, including one that came from deriving the macro list with a regex that
required a trailing comma and so missed the last entry.

The lists of macros and interpreters are written out rather than derived, because deriving them is
what produced two of those false positives. `test/ahawiki.docs-links.test.mjs` guards the link
shape for the committed pages on every run; this script is for the rest, run by hand.

**A count that surprises you is a claim about your own script first.** A throwaway written with a
shell heredoc lost a backslash, so `/\\n/g` became `/\n/g`, stripped none of the base64 wrap
markers, and reported 4,109 of 4,616 rows as corrupt. The dump was clean. Write scripts to a file
with an editor, not through the shell.

## Tidying aha00a.com after the audit (done 2026-09-10)

The owner's decisions on what the audit found on aha00a.com, applied by a one-off that is not
kept: it ends in a hard delete, and the reasoning below about committed delete scripts applies.
Each page was read, backed up, rewritten by plan, saved against the revision just read, and read
back to confirm it held the plan.

* `Computer Language` r16: the duplicate `[Php]` on the Perl line is gone; `[PHP], [ASP]` on the
  next line stays, since `[ASP]` lives only there.
* `NginxTlsForLocalhost` r3, `Visualization` r7, `curl` r3, `목소리의 형태` r3: `[TODO]` →
  `[ToDo]`, rewritten by offset through the same mask `fix-case-miss-links.mjs` uses.
* `Graphviz` r22: the two Trac `#!graphviz` blocks are `#!Mermaid` now (`graph TD` and
  `graph LR`, as the DOT said) and hold only the edges. The page shows each example's DOT source
  in a `#!Vim dot` block just above, so nothing is lost and the rendering the page meant to show
  is back. r21 tried `#!Graph` first, and it drew nothing visible: that renderer pinned the root
  node at the screen centre and let `forceCenter` pull every other node to world `(w/2, h/2)`,
  which is the canvas's bottom-right corner, under the legend box. Two nodes and one edge
  vanished there. `graph.scala.html` aims the force at the root now (the code is in
  `public/js/AhaWiki.Graph.js` since 2026-12-19); it reached the wiki with the
  2026-09-13 deploy. `AhaWiki.AdjacentPagesGraph.js`, which it was copied from, pins its root at
  `(w/2, h/2)` itself and was never affected — an earlier version of this paragraph said it was,
  from reading the one line rather than the frame around it.
* `AhaImageViewer` r77: the two `#!td` wrappers are gone and the code blocks they held stand on
  their own. The Trac `||= … =||` header line above them was never a table here and is unchanged.
* `TODO` deleted. It was a `#!redirect ToDo` stub with three revisions — r1 `= TODO` /
  `할일들.` / `아래쪽 Backlink참고.`, r2 `#!redirect TODO`, r3 `#!redirect ToDo`. The owner's
  reason: a redirect stub is still a page name, and the editor offered it in autocomplete
  whenever a new page was being written. The four links above were rewritten first, and the
  delete refused to run while any `[TODO]` link remained.

## `ToDo ApiKey` deleted (done 2026-09-13)

On the owner's instruction, for the reason given for `TODO` above: a redirect stub is still a page
name, and the editor offers it in autocomplete. It had been `#!redirect Dev Api` since 2026-08-31,
when the finished task was folded into `Dev Api`.

This was the hard delete that `DELETE /api/v1/page` performs, every revision and no undo, so two
things came first. Each of the four revisions was compared with the history of
`docs/ahawiki.net/ToDo ApiKey`, and each is byte-identical to a committed version, so the text
outlives the page:

| Revision | Saved on the wiki | Same text as commit |
|---|---|---|
| r1 | 2026-05-26 | `b1fd7cfe` |
| r2 | 2026-06-24 | `b4346b52` |
| r3 | 2026-06-25 | `c3b60d43` |
| r4, the redirect | 2026-08-31 | `b8606c1f` |

And nothing linked to it. Unlike the four case stubs below, a search of `docs/ahawiki.net/` could
answer that here: the mirror held every page of the wiki and matched it, so there was no page
outside it to miss.

The mirror file went in the same commit. Left behind, the sync reports it as "local only (never
uploaded)" on every run, which reads as a page waiting to be uploaded.

## Five more unlinked redirect stubs deleted (done 2026-09-13)

The same day, on the owner's instruction, the other redirect pages that nothing linked to went
the same way, for the same reason. "Nothing linked" was checked twice, two different ways: a
search of every mirrored page for the name in any form, and the wiki's own `CalculatedLink` rows
for `site = 2`. Neither found a link. The one hit for the email-named page was that address
inside the SQL examples on AccessControl, which is text, not a link.

| Page | Pointed at | Revision | Same text as commit |
|---|---|---|---|
| `BotApi` | `Api` | r1, 2026-06-25 | `3f1c68db` |
| `MacroGet` | `MacroGetMacroSet` | r1, 2026-05-21 | `2714a1a9` |
| `MacroSet` | `MacroGetMacroSet` | r1, 2026-05-21 | `9eff1eee` |
| | | r2, 2026-06-10 | `62706629` |
| `MacroIncludeDays` | `MacroInlineDays` | r1, 2026-08-12 | `a1c93643`, apart from a trailing newline |
| `aha00a@gmail.com` | `Aha00a` | r1, 2021-02-26 | `90127100` |

Every revision is byte-identical to the commit named, except `MacroIncludeDays`: the wiki held the
one line `#!redirect MacroInlineDays` with no newline at the end, and the mirror added one. The
deletes went through `DELETE /api/v1/page`, and the mirror files went in the same commit.

Kept, because the search found links to them: `Dev ApiKey`, `FrontPage`, `MacroError`,
`MacroInfo` and `MacroSuccess`.

## A space is part of a link's page name; old links rewritten in the database (done 2026-09-14)

Until then AhaMark read `[first rest]` as the page `first` labelled `rest`, so `[Forrest Gump]`
went to "Forrest" and showed "Gump". Now the whole bracket is the page name, spaces included, and
a label follows `|`. A target that is not a page title — a URL, `#anchor`, `Page#anchor`,
`?query`, or a prefixed one such as `schema:` or `wiki:` — still takes its label after the first
space. The grammar is `InterpreterWiki.regexLink`, pinned by `InterpreterWikiLinkSpec`; the editor's
`--[` signature writes `[date|time]` to match.

**Every link written in the old sense was rewritten to `[first|rest]`, which means the same under
both grammars, in every revision of every site, directly in the database.** That was the owner's
instruction, other users' wikis included. History had to go with it because there is no parser
version — an old revision is rendered by today's parser — and the database rather than the API
because a save adds a revision: the latest would read right and every one before it would not.

`spaced-link-labels.mjs` judges the links and writes the SQL; its header says what counts as a
link and where, and `test/spaced-link-labels.test.mjs` pins it. A link was rewritten when its
first word names a page on its site and its whole text does not. When the whole text names a page
too — `[Font Awesome]` on the page Font Awesome, `[Pachinko (TVSeries)]` — the new reading was
taken to be what the author meant, and so it was for a link whose first word names nothing, such
as `[Forrest Gump]` or `[6·25 전쟁]`. Seven links of that last kind read as a label all the same,
`[la Latin]`, `[Toolkit toolkit]`, `[BR 브라질]` and the like, and were rewritten by name
(`labelledByReview`).

| Revisions rewritten | Of them current | Comments | Links rewritten | Links left to the new reading |
|---|---|---|---|---|
| 411 of 23,093 | 39 | 1 | 1,303 | 806 |

Sites 1, 2, 6, 7, 9 and 15 had revisions rewritten; on sites 4, 8 and 11 every such link was of
the kind left alone. Every rewrite keeps the text's length, so `PageMeta.size` holds; the script
refuses to write SQL for one that would not.

**How it ran.** One transaction of UPDATEs as the database's admin account — `.my.rds.cnf` is the
read-only backup account and was refused. Each UPDATE names one revision and carries the SHA-256 of
the text it expects, and the transaction counts the rows it changed and raises an error before
COMMIT if the count is not the plan's. It was rehearsed with ROLLBACK first (411 of 411), applied
just before the deploy that shipped the grammar, and the same run wrote `undo.sql`, which puts the
dumped text back under the same guard; the ops notes say where that is kept. RDS point-in-time
recovery, seven days, is behind it.

```bash
ssh <host> 'mysql --defaults-file=~/.my.rds.cnf -D wiki_aha00a_com -B -N' > dump.tsv <<'SQL'
SELECT site, TO_BASE64(name), revision, TO_BASE64(content), TO_BASE64(IFNULL(comment, '')) FROM Page
SQL
ssh <host> 'mysql --defaults-file=~/.my.rds.cnf -D wiki_aha00a_com -B -N -e "SELECT seq, name FROM Site"' > sites.tsv
node scripts/spaced-link-labels.mjs dump.tsv sites.tsv out/
ssh <host> 'mysql --defaults-file=~/.my.rds-admin.cnf -D wiki_aha00a_com' < out/rehearse.sql
ssh <host> 'mysql --defaults-file=~/.my.rds-admin.cnf -D wiki_aha00a_com' < out/apply.sql
ssh <host> 'mysql --defaults-file=~/.my.rds.cnf -D wiki_aha00a_com -B -N' < out/check.sql | sort | uniq -c
```

**What the second check found.** The hashes and the rehearsal say only that the planned rows were
found as planned. So each current revision was also rendered before and after the rewrite through
the deployed renderer, which still read the old grammar, where the two should render alike. Eight
did not. A heading's anchor and table-of-contents entry were made by a copy of the link grammar,
six replaceAll calls that knew only the space form, so `== [KR|대한민국] ==` got the anchor
`KR|대한민국` — which every page already written with a `|` in a heading had been getting. Headings
read their links through `InterpreterWiki.linksAsText` now, and the rewrite went in with that fix
rather than ahead of it.

**Left behind, then finished (2026-09-15).** `CalculatedLink` rows are computed from a page's latest
revision when it is saved or recalculated, and a deploy recalculates nothing, so the current pages
whose links now read as whole names kept their old rows. Ten pages needed it (aha00a.com 5,
ahawiki.net 2, Oddconcepts 1, Cellivery 2). The public ones were recalculated by viewing them from
loopback (whitelisted, so no rate limit; a view recalculates one in ten), the read-restricted ones
through the admin API's `Calculate` in a logged-in session. An all-sites re-scan then parsed every
current page's content with the deployed grammar and found no `CalculatedLink` row still holding an
old first-word target — 0 across all 16 sites.

## Redundant `["quotes"]` dropped where the bare form reads the same (done 2026-09-15)

Now that `[a b]` is one page name, `["a b"]` is only needed when the bare form would read
differently: a first word ending in `:` (`[Avengers: Endgame]` reads `Avengers:` as a prefix and
`Endgame` as the label), a target starting with `?` or `#`, a name containing `|`, or edge
whitespace. Everywhere else the quotes are redundant. They were removed — `["X"]` → `[X]`,
`["X" alias]` → `[X|alias]` — directly in the database, but **only on the owner-managed sites**
(aha00a.com, ahawiki.net, Cellivery, Oddconcepts). Unlike the grammar migration this fixes nothing
— the quotes render fine — so the "every author's intent, every site" reasoning did not carry to
other people's wikis.

Only quotes whose bare form parses to the same target are candidates; the load-bearing ones stay.
"Load-bearing" turned out to be more than the colon/`?`/`#`/`|` cases: a quoted heading
(`== ["증시 분석"]`) carries the quotes into its generated anchor id, a quote inside a Table cell is
CSV quoting, a Kanban card anchor (`["#cardId" title]`) is the Kanban interpreter's own syntax, and
a WikiSyntaxPreview block displays its own source. Rather than enumerate those contexts by parsing
— a naive `[[[block]]]` pairing never converged, turning up different quotes on each pass — the safe
set is decided **by rendering**: a quote is dropped only when doing so leaves the page's HTML
byte-identical through the deployed renderer (`POST /api/renderAhaMark`). So verification is not a
step after the migration; it *is* the migration, and `CalculatedLink` needs no recompute because the
link targets never change.

Two passes:

- **All revisions, by link pattern** — `dryrun-quotes.mjs` → `link-migration-sql.mjs`. Every
  distinct `before → after` pattern (329 of them) is rendered both ways; the render-neutral ones are
  rewritten in every revision (705 of 23,116) with the same hash-guarded, one-transaction
  `apply.sql` / `undo.sql` / `check.sql` the grammar migration used, rehearsed with ROLLBACK first
  and applied as the admin account. This is block-parser based, so on prose that mixes safe and
  load-bearing quotes it cannot converge and leaves a current-page residue.
- **Current pages, by whole-page render** — `all-quotes-fix.mjs`, with `perquote-gen.mjs` /
  `perquote-apply.mjs` for the stragglers. Drop *every* candidate quote on a page and keep the
  result only if the full-page render is byte-identical; for a page that fails that (a load-bearing
  quote somewhere on it), drop quotes one at a time and keep only the individually render-neutral
  ones. No block parsing at all.

Current-page result across the four sites: 660 pages had candidate quotes; 639 were fully
render-safe and rewritten (627 rows in the database for aha00a.com / Cellivery / Oddconcepts, 12
files in the ahawiki.net docs mirror). On the remaining 21 pages, 8 more quotes on 5 pages were
render-neutral one at a time and rewritten; 115 quotes are genuinely load-bearing (mostly quoted
headings, table cells and preview/kanban blocks) and were kept. The ahawiki.net docs mirror is
edited in the repo and carried to its database by `sync` — a direct database write there would be
reverted by the next repo→db sync.

Older historical revisions keep whatever redundant quotes the first (pattern) pass could not reach.
This is harmless — they render identically — and the naive block parser cannot stably enumerate
them, so chasing full historical completeness was left undone on purpose rather than churned at.

## Pages whose names differ only by case (done 2026-09-09)

`case-duplicate-pages.mjs`. `Page.name` is `utf8mb4_bin`, so `Css` and `CSS` are two pages and
both can hold content. Sixteen such groups on aha00a.com; thirteen were already settled, one page
holding the text and the other `#!redirect`.

```bash
node scripts/case-duplicate-pages.mjs                          # report only
node scripts/case-duplicate-pages.mjs --apply --comment="..."  # write
```

English Wikipedia decided which name keeps the content, and it was **asked rather than
remembered** — its API has two traps. It upper-cases the first letter of every title, so `macOS`
comes back as `MacOS` and `sbt` as `Sbt (software)`; the article's own DISPLAYTITLE is the answer.
And a short name is often a disambiguation page, which means Wikipedia has no opinion: `JSP`,
`ASP` and `Todo` are all disambiguations. That is why `ToDo`/`TODO` was left exactly as it was —
the standard does not answer, and inventing an answer is not what tidying means.

**It swaps content; it does not rename.** `POST /api/v1/rename` is better — it moves every
revision and leaves a redirect — but it refuses when the target name is taken, and the target was
taken in every case here. Clearing the way means `DELETE`, which is `DELETE FROM Page WHERE
name = ?`: every revision of that name, gone. `CSS` held **26 revisions going back to
2008-09-23**, older than `Css` itself — it was the original page, pointed at `Css` in 2016.
Deleting it to make room would have destroyed the older history of the pair. Two ordinary writes
keep both histories; the cost is that the content's own history stays under the old name.

`Jsp` and `Snmp` were pointers written as prose — `see [wiki:JSP]` — so the reader landed on a
near-empty page and had to click again, and `PageList` counted them as pages with content. They
are `#!redirect` now, which answers 303.

Verified by fetching each afterwards: `CSS` 200 with `= CSS`, and `Css`, `Jsp`, `Snmp` all 303 to
the right place.

`AWS`/`Aws` is here too, but it had to wait for the family: `Aws` is the prefix of 21 pages, and
moving the parent alone would have left nineteen children spelled the old way. Those went first,
by rename — see the next section — and the parent came here afterwards because `AWS` was an
occupied name and rename refuses one.

## Renaming to the Wikipedia spelling (done 2026-09-09)

`wikipedia-case-renames.mjs` is the other half. `POST /api/v1/rename` is the better tool whenever
the target name is **free**: it moves every revision, leaves `#!redirect <new>` behind, and
deletes nothing.

```bash
node scripts/wikipedia-case-renames.mjs acronyms                          # report only
node scripts/wikipedia-case-renames.mjs aws --apply --comment="..."       # do it
```

Three plans. `acronyms` moved `Php` → `PHP`, `Asp.Net` → `ASP.NET`, `Asp` → `ASP`. `aws` moved
sixteen `Aws <thing>` children plus `AwsCli` → `AWS CLI`, the last page still spelled the
CamelCase way its siblings left behind years ago.

`todo` is the one where **Wikipedia is not the standard**. Its `Todo` is a disambiguation page and
settles nothing, so the wiki's own WikiWord naming decides, and that is `ToDo` — which aha00a.com
already read as. Four ahawiki.net pages were out of step: `TODO NewUserFlow` and three
`TODO-*` task documents. These are the only ones with committed copies under `docs/ahawiki.net/`,
so the rename is half the job — `git mv` the files and pull the changed pages back down.

**The four redirect stubs were then deleted, on the owner's instruction**, so the mirror is 1:1
again: 117 pages, 117 files, nothing unmirrorable. That is a hard delete —
`DELETE FROM Page WHERE site = ? AND name = ?`, every revision, no undo — so before it ran, each
stub was saved whole (one revision, one line each), and **all 121 pages were read to confirm
nothing linked to any of the four**. Grep over `docs/ahawiki.net/` would not have been enough:
those were 117 of the wiki's 121, and the four with no local copy were exactly the ones in
question. The delete script is deliberately not kept — it has no second use, and a committed
script that hard-deletes wiki pages is a hazard with no upside. What it deleted is recorded here.

The collision guard stays, because the hazard is not specific to these four: any rename to a
name that differs only by case recreates it, and the download bug it exposed was real
independently.

Four things a rename leaves behind, and this is most of what the script is:

* **The heading.** It names the page, so it moves with it. `Asp.Net` opened `= [Asp].Net`, a link
  inside a heading rather than the plain title the others had.
* **A redirect that now points at a redirect.** `AwsCodeCommit` said `#!redirect Aws CodeCommit`;
  rename that target and the reader gets a pointer to a pointer, which the renderer does not
  follow. Retargeted.
* **An index listing the old names.** The parent page is a list of its children.
* **Red links in that index.** Four entries — `Aws IAM`, `Aws Route 53` and two others — are
  pages nobody has written. There is nothing to rename, so the rename pass never sees them, and
  left alone the next person to click one writes a page under the name everything else just
  stopped using.

Links from **elsewhere** are deliberately not rewritten. A redirect is what a wiki leaves behind
on purpose, and every old link keeps working through it.

It also collapses `[Php|PHP]` back to `[PHP]`. That pipe was written by
`fix-case-miss-links.mjs` when the page was still called `Php`: it kept the reader seeing PHP
while the link reached the page. The page is called PHP now, so the pipe says nothing — but only
that exact case, because `[FFmpeg|ffmpeg]` still earns its keep and an alias that is not the new
name is a label, not a workaround.

**Both scripts are idempotent**, because they stay in the repository as the record of what was
changed and running one again has to be safe. A rename whose old name already holds the right
redirect reports "already done" — and still counts as moved, since the passes after it work from
that list. Getting that wrong the first time made the run report seventeen failures and skip the
index it was supposed to fix.

Verified against the wiki's own page list rather than the plan: 26 old names, every one a
redirect; 26 names under the new spelling; no redirect pointing at a redirect; and no old name
still holding content.

## Links that miss a page by case (done 2026-09-09)

`fix-case-miss-links.mjs` was a one-off for the eight the audit found: `[PHP]`, `[ASP]`,
`[ASP.NET]` and `[ffmpeg]` on four aha00a.com pages, where the pages are `Php`, `Asp`, `Asp.Net`
and `FFmpeg`.

```bash
node scripts/fix-case-miss-links.mjs                          # report only
node scripts/fix-case-miss-links.mjs --apply --comment="..."  # rewrite
node scripts/fix-case-miss-links.mjs --apply --comment="..." --only="Waveform"
```

It writes `[Php|PHP]`, not `[Php]`. The page names are the odd spelling here — PHP, ASP.NET and
ffmpeg are what those things are called — and one of the four pages is a CV, where changing
`ASP.NET` to `Asp.Net` would be a change to how someone presents themselves rather than a repair.
The pipe form sends the link to the page that exists and leaves the reader seeing what was written.
Renaming the pages instead would fix more links at once, but a rename is not a script's decision.

It rewrites **by offset**, not by replacing text: `[PHP]` also appears in prose about the markup,
and a page that documents the syntax shows the very shape being rewritten. The mask blanks blocks,
backticks and macros to the same length so the offsets stay true — `test/fix-case-miss-links.test.mjs`
pins that, and pins the four kinds of `[PHP]` that must be left alone.

Verified by reading each page back afterwards, rendered: `<a href="/w/FFmpeg">ffmpeg</a>`, with no
`missing` class and the text unchanged.
