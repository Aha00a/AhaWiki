# Screenshots

The pictures at the top of the repository's `README.md` and on the wiki's
[AhaWiki](https://ahawiki.net/w/AhaWiki) page. They are served from here (`/public/img/screenshots/…`
on every site), so the two show the same files and there is one set to replace.

| File | Page on ahawiki.net | What of it, in a window 1280px wide |
|---|---|---|
| `board.png` | 예시 작업 보드 | the top 720px |
| `graph.png` | 예시 지식 지도 | the graph, whole |
| `project.png` | 예시 프로젝트 홈 | the top 780px |

## Taking them again

```bash
npm run screenshots                  # the pages as the site has them now
npm run screenshots -- --checkout    # with this checkout's scripts and stylesheets
```

The second is for a change of look that is not deployed yet: these files are served by the application,
so new ones reach the wiki with the next deploy, and can go out with the change they show. The text of
the pages is the site's either way.

`scripts/screenshots.mjs` opens the three pages in headless Chrome, **not logged in** — a logged-in
screen carries the account's name in the navigation bar and, on the edit screen, the permission summary
with e-mail addresses in it. That is also why there is no picture of the editor: it needs a login. It
waits for each page to be drawn, in real time, and reduces the pictures to 256 colours with Pillow,
which takes each from about 200 KB to about 50 KB without visible loss on these flat screens.

Look at each one before committing it. The first graph shot, of 2026-11-15, showed the graph's METRICS
box lying over the page's table of contents — a layout fault of the page, not of the picture, mended the
same day. The one of 2026-12-27 showed three: names in another typeface than the page's, a name that
began under its own dot, and three names on each other. The first two were the script's and are mended;
the third was the order of the lines in the page's text (wiki page InterpreterGraph).

Until that day they were taken by a command written out here, with Chrome's `--virtual-time-budget`, and
cropped by hand. Virtual time does not wait for a graph any more: its layout was caught unfinished.
