// Whether the links of a page to other pages of its wiki are spelt the one way a page's address is
// (wiki page Dev Page, «페이지명과 URL»). test/page-name-url.test.mjs asks the sources for a line that
// spells an address by itself; this asks what came of it, the links a script writes among them.

/**
 * How `href`, as it is written on a page at `base`, should be written, or null when it is right or
 * goes to no page of that wiki. `encode` is AhaWiki.PageNameUrl.encode. A `#...` or a `?...` alone
 * is the page's own address with something after it, and names no page.
 */
export function betterSpelt(href, base, encode) {
  if (/^([#?]|$)/.test(href)) return null;
  let url;
  try { url = new URL(href, base); } catch { return null; }
  if (url.host !== new URL(base).host || !url.pathname.startsWith('/w/')) return null;
  // From the text of the href and not from `url`, which has escaped what was not.
  const [, path, after] = /^([^?#]*)(.*)$/s.exec(href.replace(/^(https?:)?\/\/[^/]*/i, ''));
  let name;
  try { name = decodeURIComponent(url.pathname.slice(3).replace(/\+/g, '%2B')); } catch { return 'an address the server can read'; }
  const right = '/w/' + encode(name);
  return path === right ? null : right + after;
}

/** The links of the page this runs in that are spelt otherwise, as [[as written, as it should be]]. */
export function oddLinks(better) {
  const encode = window.AhaWiki?.PageNameUrl?.encode;
  if (!encode) return [];
  const hrefs = [...document.querySelectorAll('a[href], link[rel="canonical"]')].map((e) => e.getAttribute('href'));
  return [...new Set(hrefs)].map((href) => [href, better(href, document.baseURI, encode)]).filter(([, right]) => right);
}
