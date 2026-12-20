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
 * **Nothing fetched off this origin but the wiki's fonts.** Any other address not on this
   origin is a dependency the bundle was supposed to remove. The fonts are the page's, not the
   bundle's: the wiki's stylesheet takes Noto Sans from Google, which `scripts/README.md` lists
   among what is left on other hosts, and the loading message is drawn in it before Mantine
   takes the page over. The check names how many font files it saw. Until 2026-11-26 it had
   no such exception and still passed, because the page was read with `--dump-dom`, which does
   not paint and so never asked for a font; `npm run harnesses` paints, and it failed there.
 * **The loading message is gone**, and on the dashboard **the two site-activity tables are
   drawn** from the canned `/api/Admin/SiteActivity` (the fixture mirrors
   `ApiAdminSiteActivitySpec`: a busy site and an idle one).
 * **The dashboard shows where readers came from**: three canned referrals, drawn in the
   «Where Readers Came From (30 days)» table with a Korean page name in it. What the server sends
   is `ReferralSpec`'s.
 * **Site Requests offers a letter** for each answered request whose requester has an address:
   four canned rows, one of each kind the page treats differently (pending, approved, rejected,
   approved with no address), and exactly two `mailto:` buttons. The checks switch themselves off
   on the other pages; go there with the navigation. Do not press the buttons -- they open the
   mail program -- but hover one to read the link. The letter itself is checked by
   `test/admin.site-request-mail.test.mjs`.
 * **The colour scheme follows `ahawiki-theme`, or the system's when nothing is stored**:
   Mantine's attribute, the class on `<html>`, and the page background actually being that dark
   or light. The theme is put there by the real script of `_themeClass.scala.html`, read from the
   template by `test/manual/lib/theme-class.js`, as the admin skeleton runs it inline. The
   stylesheets are the same as `_baseAdmin.scala.html` in the same order, because the wiki's own
   CSS sets `html` and `body` too. Open it with `?theme=dark` or `?theme=light` to store that
   theme first, and with `?theme=system` to take the stored one away: the setting outlives the
   page. The toggle beside the page title switches it, and the checks follow. The harness runner
   cannot make the system dark; wiki page Dev Theme Support says how that was checked.

What you have to look at: that Mantine is styled (cards with borders, a sidebar with the section
labels), that the chart draws and its axis labels and grid can be read in both schemes, and that
the DataTable on **User** shows its "No records" overlay
inside the table rather than across the page — that overlay is what went wrong the last time a
stylesheet silently failed to arrive. The navigation works; the dashboard checks switch themselves
off on the other pages.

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
