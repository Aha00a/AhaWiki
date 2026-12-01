// AhaWiki.DomUtil.escapeHtml: text as it may stand in markup, made in one place.
//
// Until 2026-12-01 four scripts escaped text with code of their own -- the Gantt chart's labels,
// the page view's cursor names, the table filter's drop-downs and the editor's grids -- and they
// escaped different characters. The editor's left quotes alone until 2026-11-21, and a grid cell
// lost what followed its first quote. The last test below fails when a copy comes back.
import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import vm from 'node:vm';

const load = () => {
  const window = {};
  const sandbox = { window, document: { addEventListener: () => {} } };
  vm.createContext(sandbox);
  vm.runInContext(fs.readFileSync('public/js/AhaWiki.DomUtil.js', 'utf8'), sandbox);
  return window.AhaWiki.DomUtil.escapeHtml;
};

test('every character that means something in markup is escaped, quotes included', () => {
  const escapeHtml = load();
  assert.equal(escapeHtml(`<a href="x" title='y'>Tom & Jerry</a>`), '&lt;a href=&quot;x&quot; title=&#39;y&#39;&gt;Tom &amp; Jerry&lt;/a&gt;');
  assert.equal(escapeHtml('27" monitor'), '27&quot; monitor');
  assert.equal(escapeHtml('&amp;'), '&amp;amp;');
});

test('nothing is text too, and a number is its digits', () => {
  const escapeHtml = load();
  assert.equal(escapeHtml(null), '');
  assert.equal(escapeHtml(undefined), '');
  assert.equal(escapeHtml(0), '0');
  assert.equal(escapeHtml(''), '');
});

test('no script but AhaWiki.DomUtil.js writes its own escaper', () => {
  // The admin bundle (public/js/babel) is built from its own sources and loads none of the page's scripts.
  const scripts = [];
  const walk = (dir) => fs.readdirSync(dir, { withFileTypes: true }).forEach((entry) => {
    const path = dir + '/' + entry.name;
    if (entry.isDirectory()) { if (entry.name !== 'babel') walk(path); }
    else if (path.endsWith('.js')) scripts.push(path);
  });
  walk('public/js');
  const escaping = scripts.filter((path) => /['"]&amp;['"]/.test(fs.readFileSync(path, 'utf8')));
  assert.deepEqual(escaping, ['public/js/AhaWiki.DomUtil.js']);
});
