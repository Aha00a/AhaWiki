// What click-sweep.mjs asks of a page, and how it reads the answers.
//
// The first half runs in the page, after test/manual/lib/floating-box.js has been run there: that
// file is the question itself -- is this thing on top where it is drawn -- and the harnesses ask
// it by the same file. The second half is what the script does with what comes back; it needs no
// browser, and test/click-sweep.test.mjs runs it.

// ---------------------------------------------------------------------------------------------
// In the page
// ---------------------------------------------------------------------------------------------

/**
 * Everything in the article that is there to be pressed and cannot be, as
 * `{ asked: { blockLinks, floatLinks, buttons }, found: [{ kind, what, under, where }], follow }`.
 *
 *   blockLink   a link inside a block the engine wraps (a table, a query, Markdown ...)
 *   floatLink   a link of a box that floats in the article: the contents, a #!Schema box, a date
 *               box, the line of who wrote the page
 *   button      a block's Edit or Copy button
 *
 * `follow` is the paths the article links to that begin with `followPrefix`, for a run that
 * follows them; empty without one.
 */
export function unpressable(followPrefix) {
  const article = document.querySelector('.wikiContent');
  if (!article) return { error: 'the page has no article (.wikiContent)' };
  if (typeof window.whatIsOver !== 'function') return { error: 'floating-box.js did not run in the page' };
  const say = window.namedForAReport;
  const words = (e) => (e.textContent || e.getAttribute('aria-label') || '').trim().replace(/\s+/g, ' ').slice(0, 40);
  const block = (e) => { const w = e.closest('.InterpreterRenderMetaWrapper'); return w ? (w.className.replace('InterpreterRenderMetaWrapper', '').trim() || 'section') : ''; };
  // A thing that is not drawn, or is hidden on purpose, is not there to be pressed.
  const there = (e) => { const s = getComputedStyle(e); return s.visibility !== 'hidden' && s.display !== 'none' && e.getClientRects().length > 0; };
  // A thing inside a box that scrolls sideways may be scrolled out of it: it comes into view when
  // the box is scrolled, and until then is not there either.
  const scrolledAway = (e) => {
    for (let box = e.parentElement; box && box !== article; box = box.parentElement) {
      if (getComputedStyle(box).overflowX === 'visible') continue;
      const [r, b] = [e.getBoundingClientRect(), box.getBoundingClientRect()];
      if (r.right <= b.left || r.left >= b.right) return true;
    }
    return false;
  };

  const asked = { blockLinks: 0, floatLinks: 0, buttons: 0 };
  const found = [];
  const ask = (kind, counter, e, where) => {
    if (!there(e)) return;
    const over = window.whatIsOver(e);
    if (over && scrolledAway(e)) return;
    asked[counter]++;
    if (over) found.push({ kind, what: words(e), under: say(over).slice(0, 80), where });
  };

  const floating = [...article.querySelectorAll('div')].filter((e) => getComputedStyle(e).float !== 'none');
  for (const box of floating) {
    const name = say(box).split('.').slice(0, 2).join('.');
    for (const a of box.querySelectorAll('a[href]')) if (!a.closest('.InterpreterRenderEditLink')) ask('floatLink', 'floatLinks', a, name);
  }
  for (const a of article.querySelectorAll('.InterpreterRenderMetaWrapper .InterpreterRenderContent a[href]')) {
    if (a.closest('.InterpreterRenderEditLink') || floating.some((box) => box.contains(a))) continue;
    ask('blockLink', 'blockLinks', a, block(a));
  }
  for (const b of article.querySelectorAll('a.InterpreterRenderEditLink, .InterpreterRenderCopyButton')) ask('button', 'buttons', b, block(b));

  const follow = followPrefix
    ? [...new Set([...article.querySelectorAll('a[href]')].map((a) => a.getAttribute('href')).filter((h) => h.startsWith(followPrefix)).map((h) => h.split('#')[0]))]
    : [];
  window.scrollTo(0, 0);
  return { asked, found, follow };
}

// ---------------------------------------------------------------------------------------------
// Reading it
// ---------------------------------------------------------------------------------------------

const kinds = [
  ['blockLink', 'blockLinks', 'links in blocks'],
  ['floatLink', 'floatLinks', 'links in boxes that float'],
  ['button', 'buttons', 'Edit and Copy buttons'],
];

/** What a page's row says of it: one line for each thing that cannot be pressed. */
export const linesOf = (row) => (row.error
  ? [row.error]
  : row.found.map((f) => `${f.kind === 'button' ? 'button' : 'link'} «${f.what}»${f.where ? ` in ${f.where}` : ''} is under ${f.under}`));

/**
 * An element's name without what is its own alone: its id, a class made of a hash (a code block's),
 * the title in a section's class. What is left is the kind of thing it is, which is what two pages
 * with the same fault have in common.
 */
export const kindOf = (name) => name
  .replace(/#[^.]+/, '')
  .replace(/\.class_[0-9a-f]{8,}/g, '')
  .replace(/\.(HeadingWrapper|Page)[^.]*/g, '.$1…');

/**
 * The run in numbers. A row is `{ path, asked, found }` when the page was asked and
 * `{ path, error }` when it could not be.
 */
export function summarise(rows) {
  const asked = rows.filter((r) => r.asked);
  const total = (counter) => asked.reduce((n, r) => n + r.asked[counter], 0);
  // The same fault is usually on many pages: one kind of block lying over one kind of box. Told
  // once, with how many things and on how many pages, the first three of them named.
  const faults = new Map();
  for (const r of asked) {
    for (const f of r.found) {
      const [where, under] = [kindOf(f.where), kindOf(f.under)];
      const key = `${f.kind}\t${where}\t${under}`;
      const fault = faults.get(key) || { ...f, where, under, count: 0, pages: [] };
      fault.count++;
      if (!fault.pages.includes(r.path)) fault.pages.push(r.path);
      faults.set(key, fault);
    }
  }
  return {
    pages: rows.length,
    notAsked: rows.filter((r) => !r.asked),
    withFaults: asked.filter((r) => r.found.length).length,
    asked: Object.fromEntries(kinds.map(([, counter]) => [counter, total(counter)])),
    unpressable: Object.fromEntries(kinds.map(([kind, counter]) => [counter, asked.reduce((n, r) => n + r.found.filter((f) => f.kind === kind).length, 0)])),
    faults: [...faults.values()].sort((a, b) => b.count - a.count),
  };
}

/**
 * 0 when everything asked can be pressed, 1 when something cannot or a page could not be asked,
 * 2 when no page was asked at all -- a run that says nothing, not a clean one.
 */
export const exitStatus = (s) => (s.notAsked.length === s.pages ? 2 : s.withFaults || s.notAsked.length ? 1 : 0);

/** The summary as the lines the script prints last. `readable` turns a path into what a person reads. */
export function reportLines(s, readable = (path) => path) {
  const named = (pages) => `${pages.slice(0, 3).map(readable).join(', ')}${pages.length > 3 ? `, and ${pages.length - 3} more` : ''}`;
  return [
    `${s.pages} pages, ${s.withFaults} with something that cannot be pressed${s.notAsked.length ? `, ${s.notAsked.length} not asked` : ''}`,
    ...kinds.map(([, counter, label]) => `  ${label}: ${s.asked[counter]} asked, ${s.unpressable[counter]} cannot be pressed`),
    ...(s.faults.length ? ['', 'what lies over what, the most often first', ...s.faults.map((f) =>
      `  ${f.count} ${f.kind === 'button' ? 'button' : 'link'}${f.count === 1 ? '' : 's'}${f.where ? ` in ${f.where}` : ''} under ${f.under}, on ${f.pages.length} page${f.pages.length === 1 ? '' : 's'}: ${named(f.pages)}`)] : []),
    ...(s.notAsked.length ? ['', 'not asked', ...s.notAsked.map((r) => `  ${readable(r.path)}: ${r.error}`)] : []),
  ];
}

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

/**
 * The pages a run follows to, from those a page links: not one asked already or waiting, and no
 * more than `room` of them.
 */
export function toFollow(links, seen, room) {
  const fresh = [];
  for (const path of links) {
    if (fresh.length >= room) break;
    if (seen.has(path)) continue;
    seen.add(path);
    fresh.push(path);
  }
  return fresh;
}
