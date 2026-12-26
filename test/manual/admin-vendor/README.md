# Admin vendor bundle harness

Loads the real `public/js/babel/admin.js` against the real `public/js/babel/vendor/` files, through
the same import map `_baseAdmin.scala.html` uses, with the API answered by canned JSON in the page.
No server, no login, no database, and no CDN — which is the point: the admin UI used to get React,
Mantine, recharts and the router from esm.sh, and the day esm.sh ran out of disk (2026-10-31) every
admin screen stopped at its loading message. `scripts/admin.mjs --vendor` now builds those
packages into `vendor/`, and this page is where you see that the bundle alone is enough.

What it checks, and prints as `PASS`/`FAIL` every second:

 * **No script error.** The first version of the vendor build re-exported React with
   `export *`, which compiles but leaves React's names to run time, and the browser stopped at
   `does not provide an export named 'createContext'` before drawing anything. The page looked
   like the esm.sh outage it was meant to cure.
 * **Nothing fetched off this origin.** Any address not on this origin is a dependency the
   bundle was supposed to remove. From 2026-11-26 to 2026-12-20 the wiki's fonts were let
   through: the wiki's stylesheet took Noto Sans from Google, and the loading message is drawn
   in it before Mantine takes the page over (before 11-26 the page was read with `--dump-dom`,
   which does not paint and so never asked for a font). The fonts come from
   `public/vendor/fonts/` since, linked here as `_baseAdmin.scala.html` links them, and the
   exception is gone.
 * **The loading message is gone**, and on the dashboard **the two site-activity tables are
   drawn** from the canned `/api/Admin/SiteActivity` (the fixture mirrors
   `ApiAdminSiteActivitySpec`: a busy site and an idle one).
 * **The dashboard shows where readers came from**: three canned referrals, drawn in the
   «Where Readers Came From (30 days)» table with a Korean page name in it. What the server sends
   is `ReferralSpec`'s.
 * **Site Requests offers a letter** for each answered request whose requester has an address:
   four canned rows, one of each kind the page treats differently (pending, approved, rejected,
   approved with no address), and exactly two `mailto:` buttons. The checks switch themselves off
   on the other pages; go there with the navigation, or open the page with
   `?at=/Admin/SiteRequests`. Do not press the buttons -- they open the mail program -- but hover one
   to read the link. The letter itself is checked by `test/admin.site-request-mail.test.mjs`.
 * **The colour scheme follows `ahawiki-theme`, or the system's when nothing is stored**:
   Mantine's attribute, the class on `<html>`, and the page background actually being that dark
   or light. The theme is put there by the real script of `_themeClass.scala.html`, read from the
   template by `test/manual/lib/theme-class.js`, as the admin skeleton runs it inline. The
   stylesheets are the same as `_baseAdmin.scala.html` in the same order, because the wiki's own
   CSS sets `html` and `body` too. Open it with `?theme=dark` or `?theme=light` to store that
   theme first, and with `?theme=system` to take the stored one away: the setting outlives the
   page. The toggle beside the page title switches it, and the checks follow. The harness runner
   cannot make the system dark; wiki page Dev Theme Support says how that was checked.

Then, from the dashboard, it goes through every screen the navigation has and reads the name over it,
which is the one it has in the navigation (`app/assets/js/admin/screens.js`). Until 2026-12-27 the two
were written apart, and Nickname Requests had «Dashboard» over it and Site Requests «Sites». After
that, through the screens that are lists, by the navigation as a person does, and reads what each
draws, asks of the server and sends to it:

 * **The long lists** -- User, AccessLog, a site's AccessLog, Crawler Cache, a site's Page. Each
   begins at its first page, the newest first, under an empty field and headings that say so. Words
   are looked for from the first page; another page is of the words looked for, not of those typed
   since; another order begins at the first page again. An address crawled again has the same page
   asked for again. A list with nothing in it says so inside its table (that overlay went across the
   page the last time a stylesheet silently failed to arrive), and an answer that comes after a later
   question's is not shown.
 * **RecentChanges**: a change links to its site, page, revision and editor, and the last opens User
   with the editor's name looked for.
 * **Nickname Requests and Site Requests**: which are asked for, that only one not answered yet can be
   answered, that nothing is sent for a «cancel» or a rejection without a reason, what is sent
   otherwise, that each is asked about in its own words, and that a refusal is shown.

These came on 2026-12-27, before the four lists were put on one hook (`hooks/usePagedList.js`) and
the two request screens on one component (`components/RequestList.jsx`), and on the bundle of before
some fail: on User and AccessLog the words typed went along with a page turned; a site's AccessLog,
opened from the one of all sites, kept that one's words in its field and that one's mark on its
headings, over a list asked for without them; and an editor's name opened User with nothing looked
for. Another bundle can be run with `?bundle=`:

```bash
git show ae25d55d:public/js/babel/admin.js > public/js/babel/_before.js
node scripts/harnesses.mjs "admin-vendor?bundle=/public/js/babel/_before.js"
rm public/js/babel/_before.js
```

What you have to look at: that Mantine is styled (cards with borders, a sidebar with the section
labels), and that the chart draws and its axis labels and grid can be read in both schemes. The
navigation works; the dashboard checks switch themselves off on the other pages.

## Running it

The Browser pane refuses `file://`, so serve the repository root:

```bash
python -m http.server 9998
```

and open `http://localhost:9998/test/manual/admin-vendor/`. `.claude/launch.json` has this as
`static`. The page rewrites its address to `/Admin` so the app's router has a route to match; the
static server never sees that address.

Keep the import map here the same as the template's, minus the `?v=` digests. A specifier in one
and not the other is exactly what this page exists to catch.
