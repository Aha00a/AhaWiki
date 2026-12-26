// A site's pages with something else in place of part of it: this checkout's scripts and stylesheets, or
// an instance that is up and has not been handed the site. click-sweep.mjs asks pages so, and
// screenshots.mjs takes their pictures; it was the first one's until 2026-12-27.
import { existsSync, readFileSync } from 'node:fs';
import http from 'node:http';
import { extname, join } from 'node:path';
import { rootDir } from './ahawiki.net.mjs';
import { blockingFonts, holdFontsBlocking, isFontsCss } from './wiki-fonts.mjs';

/**
 * The file of this checkout that answers `pathname` on a site, for --checkout: what /public/ (or
 * /assets/) serves comes from public/, or, for what app/assets compiles -- the stylesheets and
 * their maps -- from app/assets. null for anything else: what this checkout has not got (a
 * picture, an upload) is the site's, and so is a page or an API. Nothing outside the two
 * directories, however the path is spelt. `exists` says whether a path of the repository is a file.
 */
export function checkoutFileFor(pathname, exists) {
  const served = /^\/(?:public|assets)\/(.+)$/.exec(pathname);
  if (!served) return null;
  let file;
  try { file = decodeURIComponent(served[1]); } catch { return null; }
  if (file.split(/[\\/]/).some((part) => part === '' || part === '.' || part === '..')) return null;
  return [`public/${file}`, `app/assets/${file}`].find(exists) || null;
}

const types = { '.js': 'text/javascript; charset=utf-8', '.css': 'text/css; charset=utf-8', '.map': 'application/json', '.json': 'application/json', '.svg': 'image/svg+xml', '.png': 'image/png', '.gif': 'image/gif', '.webp': 'image/webp', '.woff2': 'font/woff2', '.woff': 'font/woff', '.ttf': 'font/ttf' };

/** This checkout's answer to a request, or null when it has none. */
function fromCheckout(request) {
  const file = checkoutFileFor(new URL(request.url).pathname, (f) => existsSync(join(rootDir, f)));
  return file && { status: 200, headers: [{ name: 'content-type', value: types[extname(file)] || 'application/octet-stream' }], body: readFileSync(join(rootDir, file)) };
}

/** What 127.0.0.1:`port` answers to a request, asked under the site's own name. */
const fromPort = (port, request) => new Promise((resolve, reject) => {
  const url = new URL(request.url);
  const asking = http.request({
    host: '127.0.0.1', port, path: url.pathname + url.search, method: request.method,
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

/**
 * Has every request `browser` makes to `origin` answered here: by a file of this checkout, with
 * `checkout`; by what the local port says, with `through`; and by the site itself for the rest. The page
 * is the site's in every respect but those -- and the wiki's fonts, which the page waits for, also when
 * neither is asked for (wiki-fonts.mjs says why).
 */
export async function answerInPlaceOfSite(browser, origin, { checkout = false, through = null } = {}) {
  if (!checkout && !through) return holdFontsBlocking(browser, origin);
  await browser.send('Fetch.enable', { patterns: [{ urlPattern: `${origin}/*` }] });
  const answered = new Set();
  setInterval(() => {
    for (const event of browser.events) {
      if (event.method !== 'Fetch.requestPaused' || answered.has(event.params.requestId)) continue;
      const { requestId, request } = event.params;
      answered.add(requestId);
      const own = checkout ? fromCheckout(request) : null;
      if (!own && !through) {
        browser.send('Fetch.continueRequest', { requestId });
        continue;
      }
      (own ? Promise.resolve(own) : fromPort(through, request)).then(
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
}
