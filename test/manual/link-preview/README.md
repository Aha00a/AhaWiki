# Link preview harness

Moves the pointer over the links of a small page with the real `AhaWiki.PageView.js` and
`adjacent.css`, answers `/api/pagePreview` and `/api/crawler` itself, each after a time of its own,
and watches every preview card that comes onto the page and goes.

What is checked:

 * **A pointer that only passes over a link asks for nothing.**
 * **A card is drawn when its answer has come.** A link to a `schema:` page shows the page's name
   and what the server says of it, and the card was never an empty one with the spinning circle
   first.
 * **A link whose page has no preview shows nothing**, at no moment, and is not asked about again.
   A calendar and the lists the engine ships are such pages: the server answers 404 for them.
 * **A slow answer** is waited for with the circle, which comes after a moment and not at once, and
   the text takes its place in the same card.
 * **An answer that comes after the pointer has left** draws nothing, and is there at once, unasked,
   when the pointer comes back.
 * **A link whose address is written escaped is its page.** The server writes a link's address with
   its letters outside ASCII and its spaces escaped since 2026-12-25, and wrote the name as it is
   until then. The page has one link each way to a page named in Korean: the first is asked about by
   the page's name, and the second shows the same card without asking again.
 * **The rest of a card**, as before: a picture and the page's colour when it has them, nothing
   asked for a link to a page that does not exist, a link out of the wiki drawn the same way, and
   no card left behind.

What the server answers for each kind of page is `SchemaPreviewSpec`'s to check, not this page's.
Why the card waits for its answer is on the wiki page Dev Page, «링크 미리보기».

## Running it

`npm run harnesses link-preview`, or serve the repository root (`python -m http.server 9998`) and
open <http://localhost:9998/test/manual/link-preview/>. It takes some ten seconds, because it waits
as a reader's pointer would, and ends in `PASS — N checks` or `FAIL — n of N`.

The script is told the page is an old revision. That is how it leaves its socket alone; nothing a
preview does depends on it.

## Trusting it

`?script=` loads another copy of the script. With the one from before the change:

```bash
git show f2912bff:public/js/AhaWiki.PageView.js > test/manual/link-preview/_old.js
node scripts/harnesses.mjs "link-preview?script=_old.js"
```

it says `FAIL — 5 of 15`: every card was a circle first, the link without a preview flashed a card
and was asked about twice, and the circle came at once. Delete the file afterwards.

## What it cannot see

The cards are found by a `MutationObserver`, so one that came and went between two frames is
counted, which a picture would miss. How a card looks is not checked: its place beside the link,
its arrow, its colours.
