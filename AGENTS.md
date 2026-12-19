# Agent Instructions

When creating new files that should be part of the change, remember to stage them with `git add` so they are not omitted from the final commit or PR.

## What is written down, and where

**Documentation lives on the wiki.** The home for this repository's documentation is
`docs/ahawiki.net/` and the live pages on `ahawiki.net` it mirrors — a new document is a wiki
page (Korean, AhaMark, synced per **AhaWikiDoc Sync** below), not a new markdown file. The
developer pages hang off the [`Dev`](docs/ahawiki.net/Dev) hub. What stays in the repository as
English markdown is this file and the READMEs that sit next to the files they describe; a
standalone `docs/*.md` was the old shape, and the last five were moved to the wiki on
2026-08-19.

**Every file under `docs/ahawiki.net/` is a page on <https://ahawiki.net>, and the two must hold
the same text.** The file name is the page name. Editing the file is half of the change; the
other half is uploading it, which **AhaWikiDoc Sync** below describes. A change that touches one of
these files is not finished until the sync reports the page in sync.

Nothing links to these from anywhere a newcomer looks, so each has been rediscovered at least
once by someone who could have read it instead. Add a line here when you add a document.

| | |
|---|---|
| [README.md](README.md) | The front door, for someone arriving from GitHub who has never heard of this: what the engine is for, how to run it, and where the real documentation is. It is a map, not a copy — every detail it needs belongs to a wiki page it links to, so there is one place to fix when that detail changes. It replaced a `README.wiki` on 2026-09-25: GitHub renders MediaWiki, but the repository's other READMEs are Markdown, and two spellings of the same thing is one more than anyone maintains. |
| [docs/ahawiki.net/Dev RunningLocally](docs/ahawiki.net/Dev%20RunningLocally) | What has to be arranged before `sbt run` produces a working server. Three things, each of which fails without naming itself. |
| [docs/ahawiki.net/Dev Deploying](docs/ahawiki.net/Dev%20Deploying) | `deploy.sh`, what it does, and why each of its awkward steps is there — including why production runs one instance and a deploy brings up a standby to answer while it restarts, and the canary: the standby first, compared page by page with the instance still on the old code by `scripts/compare-instances.sh`. And the lock on the server that keeps a second deploy from starting while one runs, or while a canary waits to be compared. Where it deploys comes from the environment — this repository names no machine. |
| [docs/ahawiki.net/Dev Testing](docs/ahawiki.net/Dev%20Testing) | How the specs get a schema, what building it from the committed dump found, and what it still does not cover. Also why they pass in any timezone, and how to check that — `sbt -Duser.timezone=…` does not reach them, because Play forks the test JVM. And what CI (`.github/workflows/ci.yml`) runs on every push and pull request to `prd`. |
| [docs/ahawiki.net/Dev Resources](docs/ahawiki.net/Dev%20Resources) | Why the app reads its files off the classpath, where the default pages live and why, and how to check nothing has gone back to relative paths. |
| [docs/ahawiki.net/Dev Logs](docs/ahawiki.net/Dev%20Logs) | Where the production log is, the three commands that turn it into a list of what is broken, and what that list held each time someone ran them. Also what the access log writes for a request -- since 2026-12-05 one that ends in an exception too, as a 500; until then such a request left no line and no `AccessLog` row, so the status column could not count them. And how the log is rolled -- daily since 2026-09-26, by `conf/logback.xml`; until then nothing rotated it, and 53 days came to 491MB. |
| [docs/ahawiki.net/Dev Database](docs/ahawiki.net/Dev%20Database) | The database itself: what the columns mean, which timezone they are in, and why a new table has to say `COLLATE=utf8mb4_bin` itself — the database default is something else, and evolution 68 found that out in production. |
| [docs/ahawiki.net/Dev SchemaOrgVocabulary](docs/ahawiki.net/Dev%20SchemaOrgVocabulary) | Where `public/schema.org/` comes from. Not what schema.org publishes: a separate repository strips the `@` and the prefixes, which is why `SchemaOrg.scala` can read `id` and `Class` directly. How to raise the version, and what the raise to 30.1 brought — including 231 foreign-vocabulary terms and the `owner` property the importer had been waiting for. |
| [docs/kanban-fixtures/](docs/kanban-fixtures/) | Input and expected output for the Kanban round-trip tests. They once spent two months gone without a build noticing; `test/kanban.roundtrip-fixtures.test.mjs` now fails by name when one is missing, and runs any new directory without being told about it. |
| [test/manual/editor-keys/](test/manual/editor-keys/) | Presses Tab and Enter in a real CodeMirror with the real editor scripts, without needing a server or a login, and checks that the table-option autocomplete offers the next word rather than the first again. Also that a key an input method has taken (`Process`) closes a pair only when what it then writes opens one: until 2026-12-13 the key right of L was taken for `'`, and on 세벌식 390, where it is ㅌ, every word starting with ㅌ came out as `ㅌ'`. Not part of `npm test` — it needs a browser. `npm run harnesses` opens it, and every harness below, in headless Chrome and says which passed. |
| [test/manual/editor-grid/](test/manual/editor-grid/) | Opens the real editor scripts on a `#!Table` and a `#!gantt` block whose cells hold quotes, edits one other cell, and checks every cell is shown whole and written back as it was. It exists because both grids cut a cell at its first `"` and the next edit saved the cut text. Same shape: a browser, no server. |
| [test/manual/editor-hotkeys/](test/manual/editor-hotkeys/) | Presses Alt+S, Alt+R and Alt+H against the real `edit.hotkeyAlt.js` and counts what gets clicked. It exists because the dispatcher once clicked the navigation bar's hints too, and Alt+H left the editor with the text unsaved. Same shape as the one above: a browser, no server. |
| [docs/ahawiki.net/Dev Mcp](docs/ahawiki.net/Dev%20Mcp) | The MCP server (`scripts/mcp.ahawiki.mjs`) that lets an agent search, read and, only when switched on, write a wiki through its API — and why it is read-only by default, why a save needs the revision it read, and why delete and rename became tools on 2026-11-22, behind the same switch as a save. |
| [docs/ahawiki.net/AiAgent](docs/ahawiki.net/AiAgent) | The same thing for a user rather than a developer: making a key, handing it to any agent through an environment variable, and a prompt to paste into an agent that can run commands. It is where the prompt lives; `Api` is the reference it points at and `Dev Mcp` the design behind the server, so none of the three repeats another. |
| [docs/ahawiki.net/Dev GraphGlow](docs/ahawiki.net/Dev%20GraphGlow) | The nebula glow under the canvas graphs, and why its numbers are what they are: clusters recomputed every 2.5 s with a 20% bonus for the current one, a colour for a node that has no cluster yet, and a frame loop of its own. Each was learned the hard way in the project it was ported from. |
| [test/manual/graph-glow/](test/manual/graph-glow/) | Draws a force graph with the real `AhaWiki.GraphGlow.js` and counts exceptions and empty frames, then lets you look at the rest. Same shape as the ones above: a browser, no server. |
| [test/manual/graph-hud/](test/manual/graph-hud/) | Draws the buttons over a force graph -- Control, Metrics and the bar along the bottom -- from the template that writes them, with the real `adjacent.css` and scripts, at each width a graph has and again in three frames as wide as phones. It measures them and clicks them: nothing out of the graph or on anything else, the legend whole or not shown, a low graph's panel scrolling, one panel at a time in a narrow graph. It exists because the buttons were folded on 2026-11-26 and checked at 390px, and on a 360px phone the legend ran out of the bar. Same shape again: a browser, no server. |
| [test/manual/graph-widening/](test/manual/graph-widening/) | Draws the Adjacent Pages graph of a small made-up wiki with the real script and counts what came into it: a page with more than 100 neighbours is drawn, with its lines to the pages that are there, and the graph does not go on through it, unless the graph is its own. It exists because until 2026-12-17 a page such as `ko`, `US` or `schema:Movie` filled most of the graph of any page that linked to it. Same shape again: a browser, no server. |
| [test/manual/graph-rest/](test/manual/graph-rest/) | Draws the Adjacent Pages graph of a made-up wiki of films with the real scripts and counts, from outside, what its layout and its canvas do: the first 500 pages are there in time, with no more than three questions out at once; a full graph comes to rest and is then drawn only by its glow, some ten times a second; no poster lies on another; a graph scrolled away stands still and goes on when it is back. It exists because until 2026-12-17 a full graph went on being laid out for as long as its page was open, a third of a core, wherever the page was scrolled to, and half of a film's posters lay under others. What the graph harnesses share is in `test/manual/lib/`. Same shape again: a browser, no server. |
| [test/manual/graph-touch/](test/manual/graph-touch/) | Moves and zooms the Adjacent Pages graph with one finger, with two, with the zoom buttons and with Ctrl and the wheel, and reads off the canvas what came of it: one finger is the page's, two are the graph's, and in fullscreen one is. It exists because until 2026-12-18 two fingers on a graph zoomed the page, and nothing a phone has moved the graph. Its touches are made by the page, and the browser does nothing with those, so its README says what still needs real ones, sent through the DevTools protocol: with the made-up ones a fault passed that real ones showed. Also that a graph is drawn in the screen's own dots, up to two to the px, where they stood before, and again by itself when its size changes: until the same day every graph was blurred on a phone. Since 2026-12-19 also the mouse, on a second graph: a page dragged is drawn where it is let go and asked for its links, and a drag off the graph and back goes on until it is let go. Both graphs take the mouse from one function since that day, `bindMouse` of `AhaWiki.D3CanvasControls.js`; each had its own until then, and the two had come apart. Same shape again: a browser, no server. |
| [test/manual/graph-block/](test/manual/graph-block/) | Runs the real `public/js/AhaWiki.Graph.js` -- what draws a `#!Graph` block and `[[PageMap]]` -- over the buttons `_graphD3CanvasLayout.scala.html` writes and the data `graph.scala.html` puts beside them, both read from the templates: two graphs on one page, one whose id begins with a digit, are each drawn once with every page in them and zoom from their buttons; a graph put in afterwards, as the editor's preview does, is drawn when asked. It exists because until 2026-12-19 that script was written into every page as four hundred inline lines with the names filled in by Twirl, and nothing could run it without a server. It reads the layout as `graph-hud` does, through `test/manual/lib/graph-layout.js`. Since 2026-12-19 it also drags and clicks their pages with the mouse: a drag off the graph and back goes on, where a `#!Graph` stopped it at its edge until then, and a click goes to the page only in a graph that links to pages. Where the pages are drawn, and the mouse, are `test/manual/lib/graph-pages.js`, which `graph-touch` reads them by too. Same shape again: a browser, no server. |
| [test/manual/kanban-board/](test/manual/kanban-board/) | Draws a `#!Kanban` board with the real `AhaWiki.Kanban.js`, Sortable and stylesheets, from the template that writes one, and answers the board's requests itself. It drags a card and a list with the pointer, drags files over the board and opens a card's dialog, and checks how each looks meanwhile -- the copy that follows the pointer, drawn as what it copies; the slot; the faded copy left behind; the closed hand over the whole page -- and again in three frames as wide as phones, where a board is tabs and its dialog comes up from the bottom. It exists because `kanban.less` carried sixty `!important` until 2026-11-26 and nothing could say which of them did anything; `test/less.important.test.mjs` lists the ones that stayed, with what each outranks, and fails for one that is not on its list. The same day its pictures showed that the copies, whose rules were the board's written out again by hand, had come to look unlike what they copied; the rules are mixins now, written once. Since 2026-12-01 it also checks that a card's footer fits in its card with the lists at their narrowest and on each phone -- the footer did not wrap, and a list at 260px scrolled sideways. Since 2026-12-02, the colour of a due date: passed, tomorrow, later, and passed in the last list, where finished cards go. Same shape again: a browser, no server. |
| [test/manual/slide-notes/](test/manual/slide-notes/) | Checks a `#!Slide` deck's speaker notes with the real `AhaWiki.Slide.js` and `wiki.css`: hidden from the audience, shown in the panel `N` opens with their headings drawn as a slide's, the next slide named without the wiki's heading number, and the presenter window `P` opens moving in step with the deck. Same shape again, except that it needs a browser that opens popups. |
| [test/manual/slide-layout/](test/manual/slide-layout/) | Draws the slide layouts `#!class` and `InterpreterSlide` mark up -- `dark`, `cover`, `cards` with `flow` and `stats`, the label over a title, a picture fitted to the slide with the line over it, and a `keynote` deck with `backdrop` and `big` titles in Pretendard -- with the real `wiki.css`, `js.js` and `AhaWiki.Slide.js`, and checks them in both themes, without the script, and -- run it so -- at several window widths. It exists because the first picture slide ran off the bottom of the slide, which no server-side spec can see, and its padding came to depend on the window, which a 1280px window cannot see; a `big` title's size is measured in the browser, and only a browser can say whether it fits. Since 2026-12-19 also that each deck's own Edit button is at the deck's top right corner: a `keynote` deck's was at the top left of the page, under the bar, because `js.js` placed it by the block's first element and that block begins with a `<link>`. Same shape as the ones above: a browser, no server. |
| [test/manual/table-sticky/](test/manual/table-sticky/) | Scrolls a page past long sorted tables -- a `#!Table` that fits, one wider than the page, and what `[[PageList]]` writes -- with the real stylesheets and `AhaWiki.StickyHeadings.js`, and measures where the headings are: under the navigation bar for a table that fits, with no scroll box inside the page; a wide table scrolling sideways only, its first column at the left. It exists because from 2026-11-18 to 12-17 a long table scrolled in a box of its own so its headings had something to stick to, and the owner did not want the scroll inside the scroll. Since 2026-12-18 also that the contents floating beside such a table, or beside a `#!Query`, can be pressed: for a day the table's box reached under them and took their clicks, with nothing to see, and a query's block always had. Same shape again: a browser, no server. |
| [test/manual/contents-float/](test/manual/contents-float/) | Draws a `#!Kanban` board and a `#!Slide` deck after a contents box floating at the right, with the real stylesheets, and checks that each begins below the contents at the page's full width and that every link of the contents is on top where it is drawn. It exists because until 2026-12-18 both lay under the contents and took the clicks meant for their links, which nothing showed: asking every page of ahawiki.net found some 45 such links on four pages. Since 2026-12-19 also a block of two paragraphs, with the real `js.js`: a link in the second can be pressed -- only a block's first element could take a click until then -- and the paragraphs stop at the contents. And since the boxes that float were lifted over every block that day: an author's `#!Html` box that lies under the contents takes none of their clicks, a `#!Schema` box does not hide its own block's Edit button, and the bar at the top stays over the contents. What it shares with `table-sticky`, the question of which link is under something, is `test/manual/lib/floating-box.js`; `scripts/click-sweep.mjs` asks the pages of a site by the same file. And a block whose first element a script replaces once the page has loaded, as an embedded tweet's does: the link in what it put there can be pressed and the block's Edit button is on it -- until 2026-12-19 `js.js` knew only the elements a block had at load, so nothing in the tweet took a click and the button went to the top left corner of the window. Same shape again: a browser, no server. |
| [test/manual/block-buttons/](test/manual/block-buttons/) | Puts a «Wiki Text \| Result» table written the way pages brought over from Trac write it -- its HTML split across `#!html` blocks, copied from what the server sends for aha00a.com's `AhaTracTable` -- in front of the real `js.js`, and checks the Edit and Copy buttons it gives the blocks: each can be pressed, none lies on another, and a block that draws nothing shows none. It exists because until 2026-12-19 the block that opens the table gave the code inside it a second Copy button, on that code's own Edit, and a block that only closes one cell and opens the next showed an Edit button on the next block's; `scripts/click-sweep.mjs` found both on its first run over all of aha00a.com. Same shape again: a browser, no server. |
| [test/manual/rating-edit/](test/manual/rating-edit/) | Presses the ratings of a `#!Query` list and of a page's own Rating block with the real `AhaWiki.Rating.js`, stylesheets and tablesorter, and answers the save itself: Enter saves and opens no other row's field, leaving the field saves, Escape does not, an emptied field takes the rating out, the − and + at its sides step what it holds by half a point without closing it, a 409 is asked again, a refusal stays in the field with its reason, and the table sorts by the new ratings afterwards. It exists because a rating has been set from where it is shown since 2026-12-18, and the first stylesheet showed the button and its field together: a cell-wide `display: block` outranks the browser's rule for `hidden`. Since 2026-12-19 also the table at the narrowest phone's width: a film's name on two lines at the most, where it had been four beside a rating column as wide as its heading, and a pressed rating's field in view with its − and +; and, in a frame 320px wide, a cell of several makers' names, which had been a word to a line. Same shape again: a browser, no server. |
| [test/manual/link-preview/](test/manual/link-preview/) | Moves the pointer over links with the real `AhaWiki.PageView.js`, answers what the server would, and watches every card that comes and goes: a preview is drawn when its answer has come, with the spinning circle only for a slow one, and a link whose page has no preview shows nothing and is not asked about twice. It exists because until 2026-12-18 half the links of a film's page -- the `schema:` ones -- flashed an empty card and took it away. What the server answers is `SchemaPreviewSpec`'s. Same shape again: a browser, no server. |
| [test/manual/diff-long-lines/](test/manual/diff-long-lines/) | Draws a diff of one-paragraph-per-line text with the real `diff.js` and `diff.css` and reports whether any column scrolls sideways and whether the two halves of side by side stay in line. Same shape again. |
| [test/manual/secret-field/](test/manual/secret-field/) | Draws a `[[Secret(...)]]` beside a `Copyable` with the real `wiki.css` and checks that the value is masked and absent from the page's text, that the copy button copies it masked, that the reveal button shows and hides it, and that the box looks like a Copyable's. Same shape again. |
| [test/manual/table-data-bars/](test/manual/table-data-bars/) | Sorts and filters the tables `#!Table` writes with the real tablesorter and stylesheets: two header rows, placeholders last both ways, units and parentheses by value, what the filter finds, `compact`, the colour scale, the value chips of `tag=`, and the bars in both themes (`?theme=dark`). `?strip` removes what the server adds for tablesorter, to see the checks fail. Since 2026-12-01 also a drop-down filter over cells that read like markup -- a `#!Map` table's Category has one -- which has to show them as text and run none: `?unescaped` leaves out `public/js/AhaWiki.Tablesorter.js`, and a cell's script runs. Same shape again: a browser, no server. |
| [test/manual/paper-contract/](test/manual/paper-contract/) | Draws a `#!Paper contract` document with the real stylesheets and measures its layout: the titles and the labels at the left edge and the body 60mm in, a label at the body's size whichever heading level wrote it, a title column that grows from 50mm to 57mm for one long word and breaks a longer one, no word drawn on two lines or cut off, and a header whose three places keep a long text on one line. It exists because a Paper's labels kept a wiki page's indent and size for as long as nobody measured them -- the contract's rules lost to the ones `.commonAhaWiki()` gives `.pageContent` -- and no server-side spec can see that. Same shape again: a browser, no server. |
| [test/manual/word-break/](test/manual/word-break/) | Draws a wiki page's text with the real stylesheets, at the page's width and in a 390px box, and checks where its lines break: between words, inside a word only when the word is wider than its line, never past the page's edge -- and that a squeezed table still gives way instead of growing as wide as its longest words, which is what tells `overflow-wrap: anywhere` from `break-word`. It exists because every page of every site broke after any letter until 2026-11-26. Same shape again. |
| [test/manual/vendor-assets/](test/manual/vendor-assets/) | Loads the third-party files under `public/vendor/` in the order the page skeleton loads them, with no server, and reports whether each library is there, whether MathJax typeset from the local tree, and whether anything was fetched off the origin. It exists because the pages took all of this from three CDNs until 2026-10-31. Since 2026-12-01 it also checks the two libraries that read a page's text: that MathJax, with its `ui/safe` extension, makes no `\href` go to `javascript:` (`?nosafe` leaves the extension out, to see that fail), and that Mermaid draws a diagram the server writes as text the same as one written as markup. Same shape again. |
| [test/manual/admin-vendor/](test/manual/admin-vendor/) | Loads the real admin bundle against the real `public/js/babel/vendor/` files with the API answered by canned JSON, and reports whether anything was fetched off the origin and whether the colour scheme follows the wiki's theme (`?theme=dark`). It exists because the admin UI once took React and Mantine from esm.sh, and the day esm.sh ran out of disk every admin screen stopped at its loading message. Same shape again: a browser, no server. |
| [public/img/screenshots/README.md](public/img/screenshots/README.md) | The pictures at the top of `README.md` and on the wiki's AhaWiki page — one set, served from there to both — and how to take them again: headless and logged out, because a logged-in edit screen shows e-mail addresses. |
| [scripts/README.md](scripts/README.md) | What each script is for: the admin bundle, the vendored page assets (`npm run vendor` — the one list of what the pages load from `public/vendor/` instead of CDNs), the external-asset check (`npm run check:cdn` — run it after changing a pinned CDN version; a 404 stylesheet is silent and one went unnoticed for months), the comparison of two instances and the sweep that opens every page in headless Chrome (the first sees the HTML, the second what the browser does with it), the comparison that draws every page with this checkout's stylesheets in place of the site's (`compare-stylesheets.mjs` — run it before deploying a rule every page inherits, at a desktop's width and a phone's; a harness holds only the text someone thought of), the sweep that asks every page whether what is there to be pressed can be (`click-sweep.mjs` — run it before deploying a change to what lies over what in a page; a link that cannot be pressed looks like one that can, and of the four such faults of two days in December 2026 none was found by looking), the one command that opens every browser harness under `test/manual/` and says which passed (`npm run harnesses` — run it before deploying a change to what a page draws or does with a key; a harness finds nothing unless it is opened, and until 2026-11-26 each was opened by hand), the wiki sync (**AhaWikiDoc Sync** below is its rules), and the bulk download that overwrites local edits without looking. |
| `docs/ahawiki.net/` | Copies of pages on the live wiki. Korean, and kept in step with it — see **AhaWikiDoc Sync** below. |

## Duplicated Code — Refactor at Two, Not Three (Absolute Rule)

**The moment the same code exists in two places is the moment to refactor it.** This repository does not use the common "rule of three." Extract while you are writing the second copy, not the third.

Divergence begins at the second copy, not the third. Once there are two, it becomes possible to fix only one of them, and once they differ the code itself no longer tells you which one is correct. Wait for the third and the job stops being "extract the shared part" and becomes "decide which of these three is right" — a decision with no original to check against. The second copy is also the only moment when extraction is cheap, because the two are still identical.

How to apply it:

 * Extract in the same commit that creates the second copy. "Copy it now, clean it up later" is what produces the third copy.
 * Lift it only as far as the nearest boundary the two call sites share: same file, then same module, then a shared utility. Lifting further than necessary is its own kind of coupling.
 * Similar is not the same as duplicated. The test is not whether two pieces of code look alike but whether they have a reason to change together. Merging two that merely resemble each other forces you to split them again with a flag at the next change, which is worse than the duplication was.
 * If you decide not to merge them, leave one line next to the second copy saying why. Without that, the next person redoes the same reasoning from scratch and usually just makes a third copy.
 * This is not only about code. The same *fact* written in two places — config, scripts, migrations, documentation — is governed by the same rule. Facts recorded in two places always drift apart.

## Documentation — In the Same Commit as the Work (Absolute Rule)

**Documentation is part of the work, not something written after it.** Update every document the change touches **in the same commit**. Do not defer it: no "document it later," no "code first, notes after." A change that lands without its documentation is **incomplete**.

> **Never split a change into a code commit and a documentation commit.** One change is one commit — landing the code first and the documentation after, or batching documentation into a later cleanup, are the same violation. The commit is the unit a reviewer and the next reader open, so *what changed and why* has to close inside it.

Deferred documentation usually never gets written. When it does, **only what was done survives and why it was done is gone.** The reasoning is only in your hands while you are working — what you measured, what turned out to be false, which alternative you rejected and why. A few days later even you cannot reconstruct it. A record without reasoning tells the next person **to investigate it all over again**.

Splitting the commits is its own problem. If code and documentation land separately, then in the window between them the two describe different moments in time — the last item of the duplication rule above (*facts recorded in two places always drift apart*) applies exactly.

What to leave behind:

 * **Why it was done this way.** The diff already says what was done.
 * **What turned out to be false.** Ruling out a wrong hypothesis keeps the next person off that path.
 * **What you decided not to do, and why.** A rejected alternative always comes back.
 * **How to undo it.** If you changed something irreversible, say so.
 * **Do not write values that go stale.** A fact that becomes wrong with time belongs in the code that looks it up, not in prose. A stale value is worse than none — it grants false confidence.
 * The commit message is documentation too: the subject says what, the body says why.
 * If you decide no documentation is needed, put **that decision** in the commit message.
 * Do not accumulate separate "docs cleanup" commits. Documentation detached from its change loses track of which change it describes.
 * Fix stale text the moment you notice it. **Wrong documentation is worse than none.**
 * One kind of staleness is checked for you: `test/ahawiki.docs-citations.test.mjs` fails when a wiki page cites a class, method, or file by a name that no longer exists in the source. That check reads names only, which is what a rename leaves behind. A name that is real but lives outside this repository goes in that file's `namedOutsideTheRepository` list with the reason it is not here.
 * The same file also checks the endpoints the pages quote — `GET /api/Admin/Site/:seq/Admins` — against `conf/routes`, which is the only thing that decides whether one exists. A page quotes a value where the route holds a parameter, so each route is matched as a pattern. A route quoted for what it once was rather than for what it answers now goes in `routesQuotedAsHistory` with the reason.
 * And it checks for a move, which a name check cannot see: a cited `Owner.member` must still be a member of `Owner`. The test finds where `Owner` is declared and looks for `member` there. `Api.adminRecentChanges` passed the name check for a month after the method went to `ApiAdminReport`. Owners declared nowhere in this repository — `Json`, `Random`, schema.org classes — are skipped. A member quoted for what it once was goes in `membersQuotedAsHistory` with the reason.

## Language — English, Except the Wiki Page Copies

This repository is public. Its readers are not limited to Korean speakers.

 * **Commit messages: English.** They are the most visible text a public repository has, and once pushed they cannot be edited without rewriting history. What a message should contain is covered by the documentation rule above.
 * **Code, comments, and identifiers: English.**
 * **Repository documentation: English.** `AGENTS.md` and the READMEs that sit next to the files they describe. Everything else is a wiki page copy — developer documentation is written on the wiki, in Korean, per the section above.
 * **`docs/ahawiki.net/`: Korean.** These are copies of pages on a Korean-language wiki. Translating them would put this repository's convention ahead of the readers those pages exist for. See the AhaWikiDoc Sync section below.

Being public also decides what does not belong in any of them: infrastructure hostnames, schema or service names belonging to other projects, credentials, and facts that go stale such as "service X is currently down." Point at the configuration file that holds the value instead of copying the value into prose.

Assume anything that reaches a public remote is permanent. A force-push moves the branch, but the old commits stay reachable by SHA on the hosting side, and every clone, fork, and cache keeps its own copy. Getting it right before the push is the only reliable control.

## AhaWikiDoc Sync

Files under `docs/ahawiki.net/` are local copies of pages on `https://ahawiki.net`, and they are
kept in step with it: after every commit that changes one, run the sync below with `--apply`, and
read its report until every page is in sync. Nobody has to ask for it.

Documents under `docs/ahawiki.net/` must use AhaMark format. Pay special attention to bullets, checkboxes, links, and code blocks:

```text
= PageTitle

== Section

 * Bullet item
  * Nested bullet item
 * [ ] Open checkbox item
 * [[CB(x)]] Checked checkbox item
 * Link to another wiki page: [PageName]
 * Link with label: [PageName|Label Text]  (the whole bracket is the page name, spaces included; the label goes after `|`)
 * Inline code uses backticks like `code`.

[[[#!Vim text
code block
multiple lines
]]]

Tables should use `InterpreterTable` blocks with TSV by default. Set the heading row count when the table has a header row, and omit it when the table has no header:

[[[#!Table tsv 1
Column A	Column B
Value A	Value B
]]]
```

Task documents under `docs/ahawiki.net/` are named `ToDo…` — that spelling, which is the wiki's own WikiWord naming. English Wikipedia's `Todo` is a disambiguation page and settles nothing, so the wiki's convention decides. They should be maintained as checkbox lists. Always update the relevant checkbox state immediately after finishing the work, as part of the same change — this is required, never optional. Do not end a task with completed work still marked as an open checkbox:

 * Use `[ ]` for open work.
 * Use `[[CB(x)]]` for completed work; flip an item to `[[CB(x)]]` as soon as that item is done and verified.
 * Do not use `[x]`; only the empty checkbox form uses square brackets.
 * Keep newly discovered follow-up work as new `[ ]` items.
 * Do not leave the ToDo document stale when the implementation status changes.

When a ToDo document is fully completed, do not keep it as a historical checklist by default:

 * Move only the durable result, decisions, API behavior, test outcome, and operational notes into the relevant non-TODO reference documents.
 * Remove transient task-management details such as completed checkbox lists, staging notes, and implementation scratch notes.
 * Remove links or Kanban cards that only point to the completed ToDo document.
 * Delete the completed ToDo document after its necessary results have been moved.
 * Sync the deletion only after the cleanup commit is reviewed and committed, following the committed-content sync rule below.
 * The agent deletes the wiki side too, after the cleanup commit is pushed and the moved content is synced (owner's decision, 2026-11-16; until then the owner deleted such pages in the browser). Use `DELETE /api/v1/page/*name` with the revision just read (MCP `ahawiki_delete_page`). A deleted page is kept with all its revisions until a site admin restores it or deletes it for good (wiki page Dev Page, «지운 페이지 보관»), so a mistake can be undone; still, delete only a ToDo page whose durable results were moved in that commit, and first make sure nothing on the wiki still links to it: `GET /api/v1/backlinks/*name` (MCP `ahawiki_backlinks`) lists the pages that do, and answers for a page that is already gone. A `wiki only` page in the sync report is therefore not expected to linger.

A sync — after a commit, or when the user asks for `AhaWikiDoc sync` — uploads committed files under `docs/ahawiki.net/` to the matching remote pages and also checks for newer remote changes that should be pulled down locally. Do not upload uncommitted local edits by default; the user should review and commit local documentation changes before they become the source for remote sync. Only include uncommitted local edits in an upload if the user explicitly asks for that exception.

**`scripts/sync.ahawiki.net.mjs` does this** — see `scripts/README.md` for its flags. Do not sync by hand. It was prose here for long enough that every sync re-implemented it, and the re-implementations kept dropping the sweep below.

```bash
npm run sync:ahawiki.net                                          # report, changes nothing
npm run sync:ahawiki.net -- --apply --comment="what changed"      # upload the local-ahead pages
```

It reads committed content only, compares by the page list's `contentHash` without downloading, re-reads each page immediately before saving so a concurrent browser edit is rejected rather than overwritten, and re-reads again afterwards to confirm the wiki holds what the file holds. The API paths it uses are routes in `conf/routes` under `controllers.ApiV1`; an endpoint rename breaks the script, and `conf/routes` is where the truth is.

Two things it will not decide for you:

 * A **diverged** page holds content that was never committed here — someone edited it in the browser. Read it, merge it into the local file, commit, then sync. Never overwrite either side blindly.
 * The save `comment` is required, and it should say what actually changed. The script only checks that you wrote one.

### Sweep every page, not only the ones the change touched

Syncing only the files a commit touched leaves a page that missed its sync stranded until someone edits it again. Two pages sat that way for months after a commit updated their documentation without syncing, and nothing surfaced it.

This is why the script always reports on **every** page, including with `--only`, and why the report is worth reading past the lines you expected.

Not every difference is drift. `manifest.json` is a download artifact rather than a page, and a wiki-only page may be a redirect stub someone added in the browser.

Neither are line endings. `.gitattributes` normalizes this tree to LF, but a file checked out before that attribute existed keeps its CRLF in the working tree while the committed content is already LF — so hashing the working file reports drift on a page nobody has touched. That is the concrete reason the script hashes the committed content rather than the file on disk. Fix such a file by deleting it and checking it out again, rather than by saving it to the wiki.

Do not commit or write API keys into this repository. Use a user-provided key for the current session or an environment variable such as `AHAWIKI_API_KEY`.
