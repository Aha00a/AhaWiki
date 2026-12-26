#!/usr/bin/env node
// Opens every page of a site in headless Chrome and asks, of everything in the article that is
// there to be pressed, whether it can be: is it the thing on top where it is drawn.
//
//   node scripts/click-sweep.mjs https://ahawiki.net              # every page the site lists
//   node scripts/click-sweep.mjs https://ahawiki.net paths.txt    # one path per line: /w/FrontPage
//     --follow=<prefix>   and the pages those link to whose path begins so, and the ones these
//                         link to in turn: --follow=/w/schema: for the pages the engine makes up
//                         from a schema term, which no list of saved pages has
//     --limit=<n>         no more than n pages followed to (200)
//     --through=<port>    ask 127.0.0.1:<port> for the site's pages, under the site's own name:
//                         an instance behind an ssh tunnel, before it is handed the site
//     --checkout          with this checkout's scripts and stylesheets in place of the site's: a
//                         change to js.js or a .less, asked of every page before it is deployed
//     --phone[=<px>]      in a phone's window, 360px wide unless given: the boxes do not float
//                         there, but a block's buttons and a table's columns are laid out anew
//     --measure           with --phone, and what a phone gets wrong, by the rules wiki page Dev
//                         Less keeps under «휴대폰에서 지키는 것»: a page wider than the window, a
//                         field whose text is under 16px, a button or field that takes a press
//                         under 24px high. Also told, and no fault: text under 12px, and what a
//                         first visit receives -- the cache is off, so every page is a first visit.
//                         With --through or --checkout what is answered here goes uncompressed,
//                         so its bytes are not what a reader receives
//
// Exit status 0 when everything asked can be pressed (and, with --measure, a phone gets nothing
// wrong), 1 when something cannot or a page could not be asked, 2 when it could not run.
//
// Why it exists: a thing that cannot be pressed looks like one that can. In two days of December
// 2026 it happened four times, and none of them was found by looking. The contents of a page of
// tables could not be pressed, because a table's box lay over them: the owner pressed one. The
// same under a query, a board and a deck, found by asking every page. A link in the second
// paragraph of a block took no click, because only a block's first element was given pointer
// events back -- found the day after links were put there and reported as working, on the
// evidence that the HTML had them. And a deck's Edit button sat under the bar at the top of the
// window, which this script found the first time it ran. compare-instances.sh sees the HTML,
// browser-sweep.mjs what the browser complains of, and compare-stylesheets.mjs where things are.
// None asks what a click would land on.
//
// What it asks: links inside the blocks the engine wraps, links in the boxes that float in the
// article (the contents, a #!Schema box, a date box, who wrote the page), and the buttons: a
// block's Edit and Copy, and since 2026-12-26 every <button> in the article, Google's over a map
// too -- one over a map had lain wholly under a link on every phone. The question itself is test/manual/lib/floating-box.js, which the harnesses
// contents-float and table-sticky ask by the same file: a thing passes if some part of it can be
// pressed, so a link whose end lies under a button is not called dead.
//
// What it cannot see: a page that needs a login, and what a page draws only after a click.
//
// It opens the pages one after another from wherever it runs, as browser-sweep.mjs does, and the
// same warning holds: from an address the wiki does not whitelist, that is what IpRateLimiter bans
// (wiki page Dev BotDetection) -- run it from one it does.
import { existsSync, readFileSync } from 'node:fs';
import http from 'node:http';
import { dirname, extname, join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { answerMs, cannotRun, isOrigin, openHeadlessChrome, sitePaths, sleep } from './lib/headless-chrome.mjs';
import { inPage } from './lib/in-page.mjs';
import { bytesReceived, checkoutFileFor, exitStatus, linesOf, phoneFaults, reportLines, summarise, toFollow, unpressable } from './lib/click-sweep.mjs';
import { readable } from './lib/stylesheet-comparison.mjs';
import { blockingFonts, holdFontsBlocking, isFontsCss } from './lib/wiki-fonts.mjs';

const usage = 'usage: node scripts/click-sweep.mjs <origin, e.g. https://ahawiki.net> [paths-file] [--follow=<path prefix>] [--limit=<n>] [--through=<port>] [--checkout] [--phone[=<px>] [--measure]]';
const args = process.argv.slice(2);
const [origin, pathsFile, ...tooMany] = args.filter((a) => !a.startsWith('--'));
const flags = new Map(args.filter((a) => a.startsWith('--')).map((a) => {
  const at = a.indexOf('=');
  return at < 0 ? [a.slice(2), true] : [a.slice(2, at), a.slice(at + 1)];
}));
const followPrefix = flags.get('follow') || '';
const limit = flags.has('limit') ? Number(flags.get('limit')) : 200;
const through = flags.has('through') ? Number(flags.get('through')) : null;
const checkout = flags.get('checkout') === true;
// A phone's width: 360px, the narrowest the owner's checks go by besides 320, unless given.
const phone = flags.has('phone') ? (flags.get('phone') === true ? 360 : Number(flags.get('phone'))) : null;
const measure = flags.get('measure') === true;
if (
  !isOrigin(origin) || tooMany.length
  || [...flags.keys()].some((name) => !['follow', 'limit', 'through', 'checkout', 'phone', 'measure'].includes(name))
  || (flags.has('measure') && !(measure && phone))
  || (flags.has('follow') && !String(followPrefix).startsWith('/'))
  || !(Number.isInteger(limit) && limit >= 0)
  || (flags.has('through') && !(Number.isInteger(through) && through > 0 && through < 65536))
  || (flags.has('checkout') && !checkout)
  || (flags.has('phone') && !(Number.isInteger(phone) && phone >= 240 && phone < 1000))
) cannotRun(usage);

const settleMs = Number(process.env.SWEEP_SETTLE_MS || 1500);
const loadMs = 20000;
const repository = join(dirname(fileURLToPath(import.meta.url)), '..');
const question = readFileSync(join(repository, 'test', 'manual', 'lib', 'floating-box.js'), 'utf8');

let paths;
let browser;
try {
  paths = await sitePaths(origin, pathsFile);
  if (!paths.length) throw new Error('no pages to open');
  browser = await openHeadlessChrome({ profilePrefix: 'click-sweep-', width: 1280, height: 900, domains: ['Page', 'Runtime', 'Network'] });
  // Chrome makes no window narrower than about 500px; a phone's is the page's to be told.
  if (phone) await browser.send('Emulation.setDeviceMetricsOverride', { width: phone, height: 780, deviceScaleFactor: 2, mobile: true });
  // What a first visit receives is what a phone on a slow line waits for. With the cache on, every
  // page after the first would have the stylesheets and fonts already.
  if (measure) await browser.send('Network.setCacheDisabled', { cacheDisabled: true });
} catch (e) {
  cannotRun(String(e));
}
const asking = [phone ? `in a window ${phone}px wide` : 'in a window 1280px wide', measure ? 'measuring what a phone gets wrong, the cache off' : '', checkout ? "with this checkout's scripts and stylesheets" : '', through ? `through 127.0.0.1:${through}` : ''];
console.log(`asking ${paths.length} pages of ${origin}${followPrefix ? ` and those under ${followPrefix}` : ''}, ${asking.filter(Boolean).join(', ')}\n`);

// --through and --checkout: every request for the site is held, and answered here. A file of this
// checkout's, for --checkout; for --through, what the local port says under the site's name; for
// anything else, the site's own answer. The page is the site's in every respect but those -- and
// the wiki's fonts.css, whose faces are blocking here, as without either flag (lib/wiki-fonts.mjs).
if (through || checkout) {
  const types = { '.js': 'text/javascript; charset=utf-8', '.css': 'text/css; charset=utf-8', '.map': 'application/json', '.json': 'application/json', '.svg': 'image/svg+xml', '.png': 'image/png', '.gif': 'image/gif', '.webp': 'image/webp', '.woff2': 'font/woff2', '.woff': 'font/woff', '.ttf': 'font/ttf' };
  const local = (request) => {
    if (!checkout) return null;
    const file = checkoutFileFor(new URL(request.url).pathname, (f) => existsSync(join(repository, f)));
    return file && { status: 200, headers: [{ name: 'content-type', value: types[extname(file)] || 'application/octet-stream' }], body: readFileSync(join(repository, file)) };
  };
  const fetched = (request) => new Promise((resolve, reject) => {
    const url = new URL(request.url);
    const asking = http.request({
      host: '127.0.0.1', port: through, path: url.pathname + url.search, method: request.method,
      headers: { ...request.headers, host: url.host, 'accept-encoding': 'identity', 'x-forwarded-proto': url.protocol.replace(':', '') },
    }, (res) => {
      const parts = [];
      res.on('data', (d) => parts.push(d));
      res.on('end', () => resolve({
        status: res.statusCode,
        headers: Object.entries(res.headers).filter(([name]) => !/^(transfer-encoding|connection)$/.test(name)).flatMap(([name, v]) => [].concat(v).map((value) => ({ name, value }))),
        body: Buffer.concat(parts),
      }));
    });
    asking.on('error', reject);
    if (request.postData) asking.write(request.postData);
    asking.end();
  });
  await browser.send('Fetch.enable', { patterns: [{ urlPattern: `${origin}/*` }] });
  const answered = new Set();
  setInterval(() => {
    for (const event of browser.events) {
      if (event.method !== 'Fetch.requestPaused' || answered.has(event.params.requestId)) continue;
      const { requestId, request } = event.params;
      answered.add(requestId);
      const mine = local(request);
      if (!mine && !through) {
        browser.send('Fetch.continueRequest', { requestId });
        continue;
      }
      (mine ? Promise.resolve(mine) : fetched(request)).then(
        (a) => {
          // The fonts rewritten, and without the length of the text they were.
          const fonts = a.status === 200 && isFontsCss(request.url);
          return browser.send('Fetch.fulfillRequest', {
            requestId, responseCode: a.status,
            responseHeaders: fonts ? a.headers.filter((h) => h.name.toLowerCase() !== 'content-length') : a.headers,
            body: (fonts ? Buffer.from(blockingFonts(a.body.toString('utf8'))) : a.body).toString('base64'),
          });
        },
        () => browser.send('Fetch.failRequest', { requestId, errorReason: 'ConnectionRefused' }),
      );
    }
  }, 10).unref();
} else {
  // The wiki's fonts blocking, so that each page is asked in them: lib/wiki-fonts.mjs.
  await holdFontsBlocking(browser, origin);
}

// Google's map comes from Google, once it is near the window (AhaWiki.Map.js), and its buttons with it.
// This waits for the maps a visit begins with, or brings each of the page's into sight and waits for it.
const mapsDrawn = (all) => `(async () => {
  for (const map of document.querySelectorAll('.interpreterMap:not(.noMap) .map')) {
    if (!map.offsetParent) continue; // behind its table
    if (${all}) map.scrollIntoView();
    else if (map.getBoundingClientRect().top > innerHeight + 600) continue;
    for (let i = 0; i < 40 && map.isConnected && !map.querySelector('.mapPin'); i++) await new Promise((r) => setTimeout(r, 200));
  }
  scrollTo(0, 0);
})()`;

/** One page: `{ asked, found, follow }`, or `{ error }` when it could not be asked. */
async function ask(path) {
  const { answered } = await browser.open(new URL(path, origin).href, loadMs);
  if (!answered) return { error: `the navigation was not answered in ${answerMs / 1000}s` };
  // An error page has nothing that cannot be pressed, and would pass -- as would every page of a
  // run the wiki has banned. Only a page that answered 200 is asked.
  const answer = browser.events.find((e) => e.method === 'Network.responseReceived' && e.params.type === 'Document');
  if (!answer) return { error: through ? `the page did not answer: is anything listening on 127.0.0.1:${through}?` : 'the page did not answer' };
  if (answer.params.response.status !== 200) return { error: `HTTP ${answer.params.response.status}` };
  // What the page does to itself after it has loaded: js.js puts the blocks' buttons where they
  // go and says which elements take a click.
  await sleep(settleMs);
  // And its fonts, which are blocking (lib/wiki-fonts.mjs): text whose font is still coming is laid
  // out in another, and moves when it comes.
  await browser.evaluate('document.fonts ? Promise.race([document.fonts.ready, new Promise((r) => setTimeout(r, 5000))]).then(() => 1) : 1');
  await browser.evaluate(mapsDrawn(false));
  // Counted before anything is asked: asking scrolls the page, and a picture further down that is
  // loaded only when it comes into view would be counted as part of the first visit.
  const bytes = measure ? bytesReceived(browser.events, origin) : null;
  await browser.evaluate(mapsDrawn(true));
  const ran = await browser.evaluate(`${question}\n'ran'`);
  if (ran !== 'ran') return { error: `the question could not be put to the page: ${ran?.error ?? ran}` };
  const pressing = await browser.evaluate(inPage(unpressable, followPrefix));
  if (!measure || pressing.error) return pressing;
  const measured = await browser.evaluate(inPage(phoneFaults));
  if (measured.error) return { error: `the page could not be measured: ${measured.error}` };
  return { ...pressing, phone: measured, bytes };
}

const rows = [];
const seen = new Set(paths);
const queue = [...paths];
let followed = 0;
for (let i = 0; i < queue.length; i++) {
  const path = queue[i];
  if (i === paths.length) console.log(`\nfollowed from those, under ${followPrefix}`);
  const started = Date.now();
  let row;
  try {
    row = { path, ...(await ask(path)) };
  } catch (e) {
    row = { path, error: String(e.message || e) };
  }
  rows.push(row);
  if (followPrefix && row.follow) {
    const fresh = toFollow(row.follow, seen, limit - followed);
    followed += fresh.length;
    queue.push(...fresh);
  }
  const state = row.error ? 'FAILED ' : row.found.length ? 'COVERED' : row.phone?.found.length ? 'PHONE  ' : 'ok     ';
  const seconds = ((Date.now() - started) / 1000).toFixed(1);
  const received = row.bytes ? `, ${Math.round(row.bytes.all / 1024)}kB` : '';
  console.log(`${state} ${readable(path)} (${seconds}s${received})${linesOf(row).slice(0, 8).map((x) => `\n    ${x}`).join('')}${linesOf(row).length > 8 ? `\n    ... and ${linesOf(row).length - 8} more` : ''}`);
  // Whatever the page still runs or loads stops here, so it cannot hold up the next one.
  await browser.send('Page.stopLoading', {}, 5000);
}

const summary = summarise(rows);
console.log(`\n${reportLines(summary, readable).join('\n')}`);
if (followPrefix && followed >= limit) console.log(`\nfollowed to ${limit} pages and no further: --limit=<n> for more`);
await browser.close();
process.exit(exitStatus(summary));
