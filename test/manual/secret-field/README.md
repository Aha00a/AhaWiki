# Secret field harness

Draws a `[[Secret(...)]]` next to a `Copyable` with the real `wiki.css`, Font Awesome and jQuery,
without a server or a login, and checks what `MacroSecret` is for:

 * **The value is masked**, and it is not in the page's text (a page's description is taken from it).
 * **The copy button copies it while it is masked**, and its "Copied!!" note still shows over the box.
 * **The reveal button shows it and masks it again**, and says which it is doing (`aria-pressed`, the icon).
 * **It looks like a Copyable**: as tall, the last button rounding the box's end, the copy button not.
   The last one is the `.MacroSecret` rule in `wiki.less`; take that rule out and this check fails.

The markup is what `MacroCopyable` and `MacroSecret` write, copied in. `WikiMacrosUnit` pins what
they write; nothing checks that this copy matches it, so change both together.

The result is printed on the page as `PASS`/`FAIL` lines. `?theme=dark` draws it in the dark theme.

## Running it

`npm run harnesses -- secret-field` opens it in headless Chrome and says whether it passed. To look
at it, serve the repository root (the Browser pane refuses `file://`):

```bash
python -m http.server 9998
```

and open `http://localhost:9998/test/manual/secret-field/`.
