# Editor key harness

Presses Tab and Enter in a real CodeMirror, with the real editor scripts loaded, and prints what
the line came out as.

It exists because the keys have gone wrong twice in a way no unit test saw: two handlers both
acted on one key, and the second one edited coordinates the first had already moved.

```
 * [JIH        with JIH0 offered, then Tab    ->  "  * JIH0H]"
 * [JIH        with JIH0 offered, then Enter  ->  " * [JIH0\n * ]"
```

It also types `[[[#!table tsv 1 ` and reads what the popup offers. That list used to be the same
at every word, so it offered `tsv` and whole first lines again and Tab wrote `tsv 1 tsv`; now
`Wiki/edit.tableOptions.js` picks by position and the harness expects only the next word.

Last, it presses the key right of L as an input method takes it -- the keydown says `Process`,
not which character is coming -- and then writes into CodeMirror what that key writes on two
Korean layouts: ㅌ, composed, on 세벌식 390, and `'` on 두벌식. Only the second may be closed.
Until 2026-12-13 the editor guessed `'` from the key's place and closed it at the keydown, so on
세벌식 390 every word starting with ㅌ came out as `ㅌ'`. The editor scripts from before that day
(`git show 447e89c8:public/js/AhaWiki.Editor.js`) make it say `"가나 ㅌ'"` and fail there.
The events are made in the page, so this is CodeMirror reading what a script put in its textarea,
not an input method; `test/editor.ime-pairs.test.mjs` holds the same cases without a browser.

And it types `genre<Tab>Dr` in a `#!Schema Movie` block: the values a property already has
are offered after its tab since 2026-12-21 (`/api/schemaPropertyValues`, here `schemaValues.json`),
so the popup offers `Drama` alone and Tab writes `genre<Tab>Drama` -- and on the empty cell,
before `Dr`, nothing is offered, so an Enter there ends the line. The editor script from before
(`git show 7bf721b1:public/js/Wiki/edit.page.js`) fails there.

And it does the same in a block of two classes, `#!Schema SoftwareApplication SoftwareSourceCode`
with a space at the line's end: the second class is offered once a letter of it is typed, without
the one the line has, and nothing before that, so an Enter after the space ends the line; the
properties are asked for with both names (`schemaProperties.json` answers here, whatever is asked);
and the value is offered as in a block of one. Until 2026-12-26 the editor read one class and
nothing after it, and such a block was offered nothing at all. The editor script from before
(`git show 231fc653:public/js/Wiki/edit.page.js`) fails those three.

And it drops a file on the page and pastes a picture into it, answers the upload itself, and
reads what went out: the CSRF token in the `Csrf-Token` header and not in the body. The server
looks for an upload's token in the header alone since 2026-12-26 (`Filters.scala`, wiki page
Dev Api), and until that day these two sent it in the body alone. An upload that goes back to
that is answered 403, and no spec would say so: `FiltersSpec` knows what the server asks for,
not what the editor sends. The editor script from before
(`git show 861b047d:public/js/Wiki/edit.page.js`) fails both.

And it goes through the list of suggestions with the other keys the list takes: the arrows, round its
ends, Escape, and Tab on the one gone to -- in CodeMirror, and in a frame of its own (`?plain`) in the
plain text box the page has when CodeMirror did not come. The two editors have one list, and each had
its keys written out for itself until 2026-12-27 (`takeAutocompleteKey` of `Wiki/edit.page.js` now).
The page links the editor's stylesheet for it: without that the list stands at the end of the page, and
going through it scrolls the page, which closes it.

## Running it

```bash
python -m http.server 9998
```

from the repository root, then open
<http://localhost:9998/test/manual/editor-keys/>. It runs by itself and ends in `PASS` or
`FAIL`. jQuery and CodeMirror are the same files the edit page uses, from `public/vendor/` (since 2026-10-31; before that from the CDNs, so it needed the internet).

Nothing else. No Play server, no database, no Redis, and no login — which is the point, because
the edit page needs one and that is what made this hard to check. `public/js/` is read straight
off disk, so whatever is in the working tree is what gets tested.

## What is real and what is not

Real: `AhaWiki.Editor.js`, `AhaWiki.CodeMirror.AhaMark.js`, `Wiki/edit.tableOptions.js`, `Wiki/edit.page.js`, CodeMirror, and
the `keydown` events. Faked: the page-name list, because fetching the real one needs a login, and
the surrounding page elements that `edit.page.js` measures on load.

## Trusting it

A harness that cannot fail is worth nothing. Before believing a `PASS`, check that it still
reproduces the bug it was built for. Take both scripts from **`e7d28758`**, the last commit
before any of the fix:

```bash
d=test/manual/editor-keys/_old && mkdir -p $d
for f in AhaWiki.Editor.js AhaWiki.CodeMirror.AhaMark.js; do
  git show e7d28758:public/js/$f > $d/$f
done
```

Point those two entries of `../lib/edit-page.js`, the list of the editor's scripts, at
`/test/manual/editor-keys/_old/…`, reload, and it should say:

```
--- Enter | popup visible "JIH0"
    after  " * [JIH0\n * ]" ch=3  MISMATCH
--- Tab | popup visible "JIH0"
    after  "  * [JIH0]" ch=9  MISMATCH
--- table option after "tsv 1 " | offered ["1","bar=all","heat=all","compact"]
    Tab -> "[[[#!table tsv 1 1"  OK
...
    after  "가나 ㅌ'" ch=4  MISMATCH, expected "가나 ㅌ" ch=4
...
FAIL — 3 of 13
```

(The ㅌ check fails there too: the guess it catches came in on 2026-05-02, before `e7d28758`.)

The table check has its own old version: `Wiki/edit.page.js` from the parent of the commit that
added `Wiki/edit.tableOptions.js` (`git log --diff-filter=A --format=%h -- public/js/Wiki/edit.tableOptions.js`).
Point the `edit.page.js` entry of `../lib/edit-page.js` at that copy and it offers `tsv`, `csv` and the whole first lines
after `tsv 1 `, and fails there -- and at what the editor learned later: the Schema value, the
block of two classes and the two uploads.

Then `git checkout` `../lib/edit-page.js` and delete `_old`. If it prints `PASS` against those scripts,
the harness is lying and the result means nothing.

**Use `e7d28758`, not `461313f7^`.** The fix is two commits — `f688ca83` stops Tab indenting
the line, `461313f7` labels the popup's keys — so `461313f7^` already contains the part that
matters and passes. This paragraph said to use it until 2026-08-16, when following its own
instructions produced a `PASS` and made a working harness look like a broken one. A check
whose failure mode is "everything looks fine" is the kind this file exists to warn about.
