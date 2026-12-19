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
//
// Exit status 0 when everything asked can be pressed, 1 when something cannot or a page could not
// be asked, 2 when it could not run.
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
// article (the contents, a #!Schema box, a date box, who wrote the page), and the blocks' Edit and
// Copy buttons. The question itself is test/manual/lib/floating-box.js, which the harnesses
// contents-float and table-sticky ask by the same file: a thing passes if some part of it can be
// pressed, so a link whose end lies under a button is not called dead.
//
// What it cannot see: a page that needs a login, what a page draws only after a click, and a
// phone -- the boxes do not float there, and nothing has lain over anything.
//
// It opens the pages one after another from wherever it runs, as browser-sweep.mjs does, and the
// same warning holds: from an address the wiki does not whitelist, that is what IpRateLimiter bans
// (wiki page Dev BotDetection) -- run it from one it does.
import { readFileSync } from 'node:fs';
import http from 'node:http';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { answerMs, cannotRun, isOrigin, openHeadlessChrome, sitePaths, sleep } from './lib/headless-chrome.mjs';
import { inPage } from './lib/in-page.mjs';
import { exitStatus, linesOf, reportLines, summarise, toFollow, unpressable } from './lib/click-sweep.mjs';
import { readable } from './lib/stylesheet-comparison.mjs';

const usage = 'usage: node scripts/click-sweep.mjs <origin, e.g. https://ahawiki.net> [paths-file] [--follow=<path prefix>] [--limit=<n>] [--through=<port>]';
const args = process.argv.slice(2);
const [origin, pathsFile, ...tooMany] = args.filter((a) => !a.startsWith('--'));
const flags = new Map(args.filter((a) => a.startsWith('--')).map((a) => {
  const at = a.indexOf('=');
  return at < 0 ? [a.slice(2), true] : [a.slice(2, at), a.slice(at + 1)];
}));
const followPrefix = flags.get('follow') || '';
const limit = flags.has('limit') ? Number(flags.get('limit')) : 200;
const through = flags.has('through') ? Number(flags.get('through')) : null;
if (
  !isOrigin(origin) || tooMany.length
  || [...flags.keys()].some((name) => !['follow', 'limit', 'through'].includes(name))
  || (flags.has('follow') && !String(followPrefix).startsWith('/'))
  || !(Number.isInteger(limit) && limit >= 0)
  || (flags.has('through') && !(Number.isInteger(through) && through > 0 && through < 65536))
) cannotRun(usage);

const settleMs = Number(process.env.SWEEP_SETTLE_MS || 1500);
const loadMs = 20000;
const question = readFileSync(join(dirname(fileURLToPath(import.meta.url)), '..', 'test', 'manual', 'lib', 'floating-box.js'), 'utf8');

let paths;
let browser;
try {
  paths = await sitePaths(origin, pathsFile);
  if (!paths.length) throw new Error('no pages to open');
  browser = await openHeadlessChrome({ profilePrefix: 'click-sweep-', width: 1280, height: 900, domains: ['Page', 'Runtime', 'Network'] });
} catch (e) {
  cannotRun(String(e));
}

// --through: every request for the site is held, asked of the local port under the site's name,
// and answered with what comes back. The page is the site's own in every respect but who drew it.
if (through) {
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
      fetched(request).then(
        (a) => browser.send('Fetch.fulfillRequest', { requestId, responseCode: a.status, responseHeaders: a.headers, body: a.body.toString('base64') }),
        () => browser.send('Fetch.failRequest', { requestId, errorReason: 'ConnectionRefused' }),
      );
    }
  }, 10).unref();
}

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
  const ran = await browser.evaluate(`${question}\n'ran'`);
  if (ran !== 'ran') return { error: `the question could not be put to the page: ${ran?.error ?? ran}` };
  return browser.evaluate(inPage(unpressable, followPrefix));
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
  const state = row.error ? 'FAILED ' : row.found.length ? 'COVERED' : 'ok     ';
  const seconds = ((Date.now() - started) / 1000).toFixed(1);
  console.log(`${state} ${readable(path)} (${seconds}s)${linesOf(row).slice(0, 8).map((x) => `\n    ${x}`).join('')}${linesOf(row).length > 8 ? `\n    ... and ${linesOf(row).length - 8} more` : ''}`);
  // Whatever the page still runs or loads stops here, so it cannot hold up the next one.
  await browser.send('Page.stopLoading', {}, 5000);
}

const summary = summarise(rows);
console.log(`\n${reportLines(summary, readable).join('\n')}`);
if (followPrefix && followed >= limit) console.log(`\nfollowed to ${limit} pages and no further: --limit=<n> for more`);
await browser.close();
process.exit(exitStatus(summary));
