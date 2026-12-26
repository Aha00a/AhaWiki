// What click-sweep.mjs asks of a page, and how it reads the answers.
//
// The first half runs in the page, after test/manual/lib/floating-box.js has been run there: that
// file is the question itself -- is this thing on top where it is drawn, and how high does it take
// a press -- and the harnesses ask it by the same file. The second half is what the script does
// with what comes back; it needs no browser, and test/click-sweep.test.mjs runs it.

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
 *   button      a block's Edit or Copy button, and since 2026-12-26 every other button in the
 *               article: those over a graph and a map, Google's own among them. On a phone one of
 *               the map's had lain wholly under the link beside it, and nothing had asked. Not
 *               the dots of a map (.mapPin): on a map of a whole country they lie on one another,
 *               and the list beside it has each place once
 *
 * `follow` is the paths the article links to that begin with `followPrefix`, for a run that
 * follows them; empty without one.
 */
export function unpressable(followPrefix) {
  const article = document.querySelector('.wikiContent');
  if (!article) return { error: 'the page has no article (.wikiContent)' };
  if (typeof window.whatIsOver !== 'function') return { error: 'floating-box.js did not run in the page' };
  const say = window.namedForAReport;
  const words = window.wordsOf;
  const block = (e) => { const w = e.closest('.InterpreterRenderMetaWrapper'); return w ? (w.className.replace('InterpreterRenderMetaWrapper', '').trim() || 'section') : ''; };
  const there = window.isDrawn;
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
  for (const b of article.querySelectorAll('a.InterpreterRenderEditLink, .InterpreterRenderCopyButton, button:not(.mapPin)')) ask('button', 'buttons', b, block(b));

  const follow = followPrefix
    ? [...new Set([...article.querySelectorAll('a[href]')].map((a) => a.getAttribute('href')).filter((h) => h.startsWith(followPrefix)).map((h) => h.split('#')[0]))]
    : [];
  window.scrollTo(0, 0);
  return { asked, found, follow };
}

/**
 * What a phone gets wrong on the page, by the rules wiki page Dev Less keeps under «휴대폰에서
 * 지키는 것», as `{ asked: { fields, targets }, found: [{ kind, what, where, detail }], smallText }`.
 * Asked in a phone's window (--phone), after floating-box.js has been run in the page.
 *
 *   wider    the page is wider than the window, and slides sideways under a thumb. `where` is the
 *            outermost thing that sticks out of it
 *   field    a field whose text is under 16px: iOS zooms the page in when one is pressed, and does
 *            not zoom back
 *   target   a button or a field that takes a press less than 24px high, WCAG 2.2's minimum, where
 *            a press 11px above or below its middle lands on something else that is pressed: a
 *            link, another button, a column's heading that sorts. A press that lands on nothing
 *            pressable is WCAG's spacing exception, and passes: a fold button 22px high in a small
 *            heading misses into the heading's words, which do nothing. Its height only: the fold
 *            button is narrow on purpose, its heading's number beside it. A link is not asked;
 *            WCAG exempts one in a line of text. Nor is what Google draws on its map: real touches
 *            opened a marker from 9px outside its dot (2026-12-26), so its box is not what takes
 *            the press
 *
 * `smallText` is `[{ where, size, count }]`, the text drawn under 12px. No rule forbids it yet --
 * `<small>` and `.trivial` are 11px on purpose, and the same section leaves the rest to the owner
 * -- so it is counted, and is not a fault.
 */
export function phoneFaults() {
  if (typeof window.pressedAt !== 'function') return { error: 'floating-box.js did not run in the page' };
  const say = window.namedForAReport;
  const words = window.wordsOf;
  const there = window.isDrawn;
  window.scrollTo(0, 0);
  const width = document.documentElement.clientWidth;
  const found = [];

  const page = document.documentElement.scrollWidth;
  if (page > width) {
    // The outermost things that stick out: inside one, what sticks out is its own business. Not
    // inside a box that clips or scrolls sideways, which keeps what it holds off the page.
    const out = [];
    const look = (parent) => {
      for (const e of parent.children) {
        if (!there(e) || getComputedStyle(e).position === 'fixed') continue;
        const right = e.getBoundingClientRect().right;
        if (right > width + 1) out.push([e, right]);
        else if (getComputedStyle(e).overflowX === 'visible') look(e);
      }
    };
    look(document.body);
    if (!out.length) out.push([document.documentElement, page]);
    for (const [e, right] of out.slice(0, 3)) found.push({ kind: 'wider', what: words(e), where: say(e), detail: `reaches ${Math.round(right)}px of a ${page}px page in a ${width}px window` });
  }

  const typed = (e) => e.tagName !== 'INPUT' || !/^(hidden|radio|checkbox|button|submit|reset|image|range|color|file)$/i.test(e.type);
  const fields = [...document.querySelectorAll('input, select, textarea')].filter((e) => typed(e) && !e.disabled && there(e));
  for (const e of fields) {
    const size = parseFloat(getComputedStyle(e).fontSize);
    if (size < 16) found.push({ kind: 'field', what: words(e), where: say(e), detail: `${size}px` });
  }

  const targets = [...document.querySelectorAll('button, input, select, textarea, summary, [role="button"]')]
    .filter((e) => e.type !== 'hidden' && !e.disabled && there(e) && !e.closest('.gm-style'));
  const pressable = 'a[href], button, input, select, textarea, summary, label, [role="button"], [tabindex]:not([tabindex="-1"])';
  for (const e of targets) {
    const box = e.getBoundingClientRect();
    if (box.height >= 24) continue;
    e.scrollIntoView({ block: 'center', inline: 'center' });
    // Brought into view, it may still lie under something that stays put while its box scrolls
    // sideways: the first column of a sorted table, whose filter input then covers the input of
    // the column scrolled under it. It is pressed when it comes out from under it, so its size is
    // not asked about here. Until 2026-12-20 it was, and the press 11px above it -- landing, like
    // its middle, on the column's input -- counted as a press beside a small target: eight such
    // filter inputs on four ahawiki.net pages, none of them too close to anything when in view.
    if (!window.pressedAt(e, 0)) continue;
    for (const dy of [-11, 11]) {
      if (window.pressedAt(e, dy)) continue;
      // Nor is a press on what the button is part of a press on something else: a schema box's
      // heading folds the box, as the fold button in it does.
      const other = window.pressAt(e, dy)?.closest(pressable);
      if (!other || other.contains(e)) continue;
      found.push({ kind: 'target', what: words(e), where: say(e), detail: `${Math.round(box.width)}x${Math.round(box.height)}`, instead: `${dy < 0 ? 'above' : 'below'} it, ${say(other).slice(0, 60)}` });
      break;
    }
  }

  const small = new Map();
  const walker = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT);
  for (let node = walker.nextNode(); node; node = walker.nextNode()) {
    const e = node.parentElement;
    if (!node.textContent.trim() || !e || /^(SCRIPT|STYLE|NOSCRIPT|TEMPLATE)$/.test(e.tagName) || !there(e)) continue;
    const size = parseFloat(getComputedStyle(e).fontSize);
    // Text of no size is not read, and neither is text squeezed into a pixel for screen readers.
    const box = e.getBoundingClientRect();
    if (size >= 12 || size === 0 || box.width <= 1 || box.height <= 1) continue;
    const key = `${say(e)}\t${size}`;
    small.set(key, (small.get(key) || 0) + 1);
  }
  const smallText = [...small].map(([key, count]) => { const [where, size] = key.split('\t'); return { where, size: Number(size), count }; });

  window.scrollTo(0, 0);
  return { asked: { fields: fields.length, targets: targets.length }, found, smallText };
}

// ---------------------------------------------------------------------------------------------
// Reading it
// ---------------------------------------------------------------------------------------------

const kinds = [
  ['blockLink', 'blockLinks', 'links in blocks'],
  ['floatLink', 'floatLinks', 'links in boxes that float'],
  ['button', 'buttons', 'buttons'],
];

const phoneLine = {
  wider: (f) => `${f.where} sticks out of the window: it ${f.detail}`,
  field: (f) => `field «${f.what}» ${f.where} has ${f.detail} text, under 16px`,
  target: (f) => `«${f.what}» ${f.where} is ${f.detail}, and a press under 24px high goes ${f.instead}`,
};

/**
 * What a page's row says of it: one line for each thing that cannot be pressed, and, for a page
 * measured in a phone's window (--measure), for each thing a phone gets wrong.
 */
export const linesOf = (row) => (row.error
  ? [row.error]
  : [
    ...row.found.map((f) => `${f.kind === 'button' ? 'button' : 'link'} «${f.what}»${f.where ? ` in ${f.where}` : ''} is under ${f.under}`),
    ...(row.phone ? row.phone.found.map((f) => phoneLine[f.kind](f)) : []),
  ]);

/**
 * What a page received while it loaded, from the protocol's events: `{ all, offOrigin, requests }`
 * in bytes as they came over the wire. `offOrigin` is what came from anywhere but `origin`.
 */
export function bytesReceived(events, origin) {
  const urls = new Map(events.filter((e) => e.method === 'Network.requestWillBeSent').map((e) => [e.params.requestId, e.params.request.url]));
  let all = 0;
  let offOrigin = 0;
  let requests = 0;
  for (const e of events) {
    if (e.method !== 'Network.loadingFinished') continue;
    const n = e.params.encodedDataLength || 0;
    all += n;
    requests++;
    const url = urls.get(e.params.requestId) || '';
    if (!url.startsWith(`${origin}/`) && !url.startsWith('data:')) offOrigin += n;
  }
  return { all, offOrigin, requests };
}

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
  const measured = asked.filter((r) => r.phone);
  return {
    pages: rows.length,
    notAsked: rows.filter((r) => !r.asked),
    withFaults: asked.filter((r) => r.found.length).length,
    asked: Object.fromEntries(kinds.map(([, counter]) => [counter, total(counter)])),
    unpressable: Object.fromEntries(kinds.map(([kind, counter]) => [counter, asked.reduce((n, r) => n + r.found.filter((f) => f.kind === kind).length, 0)])),
    faults: [...faults.values()].sort((a, b) => b.count - a.count),
    phone: measured.length ? summarisePhone(measured) : null,
  };
}

/** What the pages measured in a phone's window come to: the same fault told once, as above. */
function summarisePhone(rows) {
  const tally = (key, make, add) => (map, item, path) => {
    const k = key(item);
    const entry = map.get(k) || { ...make(item), count: 0, pages: [] };
    entry.count += add(item);
    if (!entry.pages.includes(path)) entry.pages.push(path);
    map.set(k, entry);
  };
  const fault = tally((f) => `${f.kind}\t${kindOf(f.where)}`, (f) => ({ kind: f.kind, where: kindOf(f.where), detail: f.detail }), () => 1);
  const text = tally((t) => `${kindOf(t.where)}\t${t.size}`, (t) => ({ where: kindOf(t.where), size: t.size }), (t) => t.count);
  const faults = new Map();
  const small = new Map();
  for (const r of rows) {
    for (const f of r.phone.found) fault(faults, f, r.path);
    for (const t of r.phone.smallText) text(small, t, r.path);
  }
  const count = (kind) => rows.reduce((n, r) => n + r.phone.found.filter((f) => f.kind === kind).length, 0);
  return {
    pages: rows.length,
    withFaults: rows.filter((r) => r.phone.found.length).length,
    asked: { fields: rows.reduce((n, r) => n + r.phone.asked.fields, 0), targets: rows.reduce((n, r) => n + r.phone.asked.targets, 0) },
    wider: rows.filter((r) => r.phone.found.some((f) => f.kind === 'wider')).length,
    smallFields: count('field'),
    smallTargets: count('target'),
    faults: [...faults.values()].sort((a, b) => b.count - a.count),
    smallText: [...small.values()].sort((a, b) => b.count - a.count),
    smallTextPages: rows.filter((r) => r.phone.smallText.length).length,
    bytes: rows.filter((r) => r.bytes).map((r) => ({ path: r.path, ...r.bytes })).sort((a, b) => b.all - a.all),
  };
}

/**
 * 0 when everything asked can be pressed, and, in a phone's window with --measure, a phone gets
 * nothing wrong; 1 when something cannot be pressed, a phone gets something wrong, or a page could
 * not be asked; 2 when no page was asked at all -- a run that says nothing, not a clean one. Text
 * under 12px and the bytes received are told, and change nothing here.
 */
export const exitStatus = (s) => (s.notAsked.length === s.pages ? 2
  : s.withFaults || s.phone?.withFaults || s.notAsked.length ? 1 : 0);

/** The summary as the lines the script prints last. `readable` turns a path into what a person reads. */
export function reportLines(s, readable = (path) => path) {
  const named = (pages) => `${pages.slice(0, 3).map(readable).join(', ')}${pages.length > 3 ? `, and ${pages.length - 3} more` : ''}`;
  return [
    `${s.pages} pages, ${s.withFaults} with something that cannot be pressed${s.notAsked.length ? `, ${s.notAsked.length} not asked` : ''}`,
    ...kinds.map(([, counter, label]) => `  ${label}: ${s.asked[counter]} asked, ${s.unpressable[counter]} cannot be pressed`),
    ...(s.faults.length ? ['', 'what lies over what, the most often first', ...s.faults.map((f) =>
      `  ${f.count} ${f.kind === 'button' ? 'button' : 'link'}${f.count === 1 ? '' : 's'}${f.where ? ` in ${f.where}` : ''} under ${f.under}, on ${f.pages.length} page${f.pages.length === 1 ? '' : 's'}: ${named(f.pages)}`)] : []),
    ...(s.phone ? phoneReportLines(s.phone, named, readable) : []),
    ...(s.notAsked.length ? ['', 'not asked', ...s.notAsked.map((r) => `  ${readable(r.path)}: ${r.error}`)] : []),
  ];
}

const kB = (bytes) => `${Math.round(bytes / 1024)}kB`;
const plural = (n, word) => `${n} ${word}${n === 1 ? '' : 's'}`;
const phoneFault = {
  wider: (f) => `${f.where} sticking out of the window`,
  field: (f) => `${f.count === 1 ? 'field' : 'fields'} ${f.where} with text under 16px`,
  target: (f) => `${f.where} taking a press under 24px high`,
};

function phoneReportLines(p, named, readable) {
  const sizes = p.bytes.map((b) => b.all).sort((a, b) => a - b);
  return [
    '',
    `in a phone's window: ${p.withFaults} of ${plural(p.pages, 'page')} with something a phone gets wrong`,
    `  pages wider than the window: ${p.wider}`,
    `  fields: ${p.asked.fields} asked, ${p.smallFields} with text under 16px`,
    `  buttons and fields: ${p.asked.targets} asked, ${p.smallTargets} taking a press under 24px high`,
    ...(p.faults.length ? ['', 'what a phone gets wrong, the most often first', ...p.faults.map((f) =>
      `  ${f.count} ${phoneFault[f.kind](f)}, on ${plural(f.pages.length, 'page')}: ${named(f.pages)}`)] : []),
    ...(p.smallText.length ? ['', `text under 12px, which no rule forbids yet (wiki page Dev Less), on ${plural(p.smallTextPages, 'page')}, the most first`,
      ...p.smallText.slice(0, 5).map((t) => `  ${t.count} in ${t.where} at ${t.size}px, on ${plural(t.pages.length, 'page')}`)] : []),
    ...(sizes.length ? ['', `received on a first visit, before anything is scrolled: ${kB(sizes[Math.floor((sizes.length - 1) / 2)])} the median page; the most`,
      ...p.bytes.slice(0, 3).map((b) => `  ${kB(b.all)} ${readable(b.path)}${b.offOrigin ? `, ${kB(b.offOrigin)} of it from other sites` : ''}`)] : []),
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
