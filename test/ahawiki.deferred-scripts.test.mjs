// A page's text does not wait for its scripts. Until 2026-12-18 every script of the page skeleton stood
// in the head without `defer`, and a phone on a slow line read none of the page until all of them had
// come: 3.7 seconds where it now takes some two (wiki page Dev Page). One tag without the word is
// enough to bring part of that back, and nothing else on a page would show it.
import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import { execFileSync } from 'node:child_process';

const templates = execFileSync('git', ['ls-files', 'app/views'], { encoding: 'utf8' }).split('\n').filter((f) => f.endsWith('.html'));
const read = (file) => fs.readFileSync(file, 'utf8').replace(/@\*[\s\S]*?\*@/g, '');     // without Twirl comments
const skeleton = read('app/views/_baseSkeleton.scala.html');
const jquery = 'vendor/jquery/jquery.min.js';

// Every <script ... src=...> of a template, with the file it names.
const tags = (text) => [...text.matchAll(/<script\b((?:[^>"]|"(?:@[\w.]+\("[^"]*"\)|[^"])*")*)>/g)]
  .map(([whole, attributes]) => ({ whole, attributes, file: /\bsrc="@logics\.PublicAsset\.url\("([^"]+)"\)"/.exec(attributes)?.[1], src: /\bsrc="/.test(attributes) }))
  .filter((tag) => tag.src);

test('the tags are read at all', () => {
  const files = tags(skeleton).map((tag) => tag.file);
  assert.ok(files.includes(jquery) && files.includes('js/js.js') && files.includes('js/AhaWiki.KanbanLoader.js'));
  assert.equal(files.length, (skeleton.match(/<script[^>]*\bsrc="/g) || []).length);
});

test('every script a wiki page loads is deferred, but jQuery', () => {
  const holdingUp = templates.filter((file) => !file.includes('/Admin/')).flatMap((file) => tags(read(file))
    .filter((tag) => tag.file !== jquery && !/\b(defer|async)\b/.test(tag.attributes))
    .map((tag) => `${file}: ${tag.file || tag.whole}`));
  assert.deepEqual(holdingUp, [], 'add `defer`; it keeps the order the tags stand in');
});

test('jQuery is not deferred, and stands before every other', () => {
  const all = tags(skeleton);
  assert.equal(all[0].file, jquery);
  assert.doesNotMatch(all[0].attributes, /\b(defer|async)\b/, 'a page\'s own text may use $ as it is read');
});

test('what few pages need is not on every page', () => {
  const everywhere = tags(skeleton).map((tag) => tag.file);
  for (const file of ['vendor/d3/d3.min.js', 'vendor/sortablejs/Sortable.min.js', 'vendor/jquery-form/jquery.form.min.js',
    'vendor/jquery-validation/jquery.validate.min.js', 'vendor/mermaid/mermaid.min.js', 'vendor/mathjax/tex-chtml.js', 'js/AhaWiki.Kanban.js']) {
    assert.ok(!everywhere.includes(file), file);
  }
});

// An inline script runs as it is read, before the deferred ones. So outside $(...) it may use jQuery and
// the browser, and nothing that comes in a deferred file.
test('an inline script uses a deferred library only once the page is ready', () => {
  // applicationConf.AhaWiki is the server's configuration, written into the script by the template.
  const late = /(?:\bwindow\.|(?<![\w.]))AhaWiki\.\w|\bd3\.|\bdayjs\b|\bSortable\b|\becharts\b|\bCodeMirror\b|\.(?:tablesorter|mark|autocomplete|ajaxForm|validate)\(|\blocation\.params\b/;
  const early = templates.filter((file) => !file.includes('/Admin/')).flatMap((file) => {
    const text = read(file);
    return [...text.matchAll(/<script(?![^>]*\bsrc=)(?![^>]*type="(?:text\/html|application\/ld\+json)")[^>]*>([\s\S]*?)<\/script>/g)]
      .map(([, code]) => topLevel(code)).filter((code) => late.test(code)).map((code) => `${file}: ${late.exec(code)[0]}`);
  });
  assert.deepEqual(early, [], 'move it into $(function () { ... })');
});

// What of a script runs as it is read: without its comments and without the bodies of its functions.
// Functions called at once, (function () { ... })(), do run, and keep theirs.
function topLevel(code) {
  let s = code.replace(/\/\*[\s\S]*?\*\//g, '').replace(/(^|[^:'"])\/\/[^\n]*/g, '$1');
  const opening = /(\(\s*)?(?:function\b[^({]*\([^)]*\)|\([^()]*\)\s*=>|\b\w+\s*=>)\s*\{/g;
  let out = '', at = 0, found;
  while ((found = opening.exec(s))) {
    let depth = 1, i = opening.lastIndex;
    for (; i < s.length && depth; i++) depth += s[i] === '{' ? 1 : s[i] === '}' ? -1 : 0;
    if (found[1] && /^\s*(\)\s*\(|\(\s*\)\s*\))/.test(s.slice(i)) && !/[\w$]\s*$/.test(s.slice(0, found.index))) continue;   // called at once: read on inside it
    out += s.slice(at, found.index) + '{}';
    at = opening.lastIndex = i;
  }
  return out + s.slice(at);
}

test('what runs at once is told from what runs later', () => {
  assert.doesNotMatch(topLevel('$(function () { dayjs(); });'), /dayjs/);
  assert.doesNotMatch(topLevel('function go() { if (a) { dayjs(); } }'), /dayjs/);
  assert.doesNotMatch(topLevel('const f = () => { dayjs(); };'), /dayjs/);
  assert.match(topLevel('(function () { dayjs(); })();'), /dayjs/);
  assert.match(topLevel('(function () { function later() { d3.x(); } dayjs(); })();'), /dayjs/);
  assert.doesNotMatch(topLevel('(function () { function later() { d3.x(); } dayjs(); })();'), /d3/);
  assert.match(topLevel('dayjs.extend(x);'), /dayjs/);
  assert.match(topLevel('$(function () { a(); }); dayjs.extend(x);'), /dayjs/);
});
