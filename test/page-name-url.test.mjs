// A page has one address: /w/ and its name, spelt one way. The server spells it with
// logics.wikis.PageNameUrl.encode and a script with AhaWiki.PageNameUrl.encode, the same rule
// written twice because it runs in two places. This file holds the script's to
// test/page-name-url.fixture.json, a list of names and their addresses; PageNameUrlSpec.scala holds
// the server's to the same list, so the two cannot come apart without one of them failing.
//
// The last tests read the sources. Until 2026-12-25 a page had two addresses -- /w/schema:Movie from a
// link in a page's text, /w/schema%3AMovie from the canonical link, the sitemap and every script --
// because the address was written out wherever one was needed: sixty-one of sixty-three pages asked
// that day held both. They fail when a file spells an address by itself again.
import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import vm from 'node:vm';
import { execFileSync } from 'node:child_process';
import { betterSpelt } from '../scripts/lib/page-links.mjs';

const examples = JSON.parse(fs.readFileSync('test/page-name-url.fixture.json', 'utf8'));

const load = () => {
  const window = {};
  const sandbox = { window };
  vm.createContext(sandbox);
  vm.runInContext(fs.readFileSync('public/js/AhaWiki.PageNameUrl.js', 'utf8'), sandbox);
  return window.AhaWiki.PageNameUrl.encode;
};

test('the list holds the names the rule is about', () => {
  const names = examples.map((e) => e.name).join('\n');
  for (const mark of [':', ',', ' ', '?', '#', '%', '&', '+', '/', '"', '(', "'"]) assert.ok(names.includes(mark), `a name with ${mark}`);
  assert.match(names, /[가-힣]/, 'a name in Korean');
});

test('a script spells every name as the list has it', () => {
  const encode = load();
  for (const { name, encoded } of examples) assert.equal(encode(name), encoded, name);
});

test('a colon and a comma are written as they are, and no other mark that encodeURIComponent escapes', () => {
  const encode = load();
  for (let code = 0x20; code < 0x7f; code++) {
    const mark = String.fromCharCode(code);
    assert.equal(encode(mark), mark === ':' || mark === ',' ? mark : encodeURIComponent(mark), JSON.stringify(mark));
  }
});

test('an address comes back as its name, and so does the spelling of before 2026-12-25', () => {
  for (const { name, encoded } of examples) {
    assert.equal(decodeURIComponent(encoded), name);
    assert.equal(decodeURIComponent(encodeURIComponent(name)), name, 'the colon and the comma escaped');
  }
});

// scripts/browser-sweep.mjs asks this of every link of every page it opens.
test('a link to a page is told apart from one spelt otherwise, and what it should be is said', () => {
  const encode = load();
  const better = (href) => betterSpelt(href, 'https://wiki.test/w/Dev%20Page?action=blame', encode);
  for (const { name, encoded } of examples) {
    for (const after of ['', '?revision=3', '#절']) {
      assert.equal(better(`/w/${encoded}${after}`), null, name);
      assert.equal(better(`https://wiki.test/w/${encoded}${after}`), null, name);
      const escaped = encodeURIComponent(name);
      assert.equal(better(`/w/${escaped}${after}`), escaped === encoded ? null : `/w/${encoded}${after}`, name);
    }
  }
  assert.equal(better('/w/화려한 휴가'), '/w/%ED%99%94%EB%A0%A4%ED%95%9C%20%ED%9C%B4%EA%B0%80', 'letters as they are, which a browser escapes by itself');
  assert.equal(better('/w/AC/DC'), '/w/AC%2FDC');
  assert.equal(better('/w/C++'), '/w/C%2B%2B', 'the server reads + as itself');
  assert.equal(better('FrontPage'), '/w/FrontPage', 'a name alone, which goes elsewhere from another path');
  assert.equal(better('/w/100%'), 'an address the server can read');
  for (const none of ['', '#목차', '?action=history', '/api/links/schema%3AMovie', '/search?q=%3A', 'https://other.test/w/schema%3AMovie', 'mailto:a@wiki.test', 'https://']) assert.equal(better(none), null, none);
});

// The admin screens' links, which are built in the bundle's own sources (app/assets/js/admin/utils.js)
// from the script above. They were not looked at in a browser until the day's change was out, and
// one table of three went round the spelling: where a reader landed is kept as a decoded path.
test('the admin tables spell a page as the list has it, from a name and from where a reader landed', async () => {
  globalThis.window = globalThis.window || {};
  const { resolvePageUrl, resolveLandingUrl, resolveRevisionUrl, resolveSourceUrl } = await import('../app/assets/js/admin/utils.js');
  for (const { name, encoded } of examples) {
    assert.equal(resolvePageUrl('https://wiki.test', name), 'https://wiki.test/w/' + encoded, name);
    assert.equal(resolveLandingUrl('https://wiki.test', '/w/' + name), 'https://wiki.test/w/' + encoded, name);
  }
  assert.equal(resolveLandingUrl('https://wiki.test', '/'), 'https://wiki.test/');
  assert.equal(resolvePageUrl('', 'FrontPage'), '', 'a site with no address has no link');
  assert.equal(resolveLandingUrl('', '/w/FrontPage'), '');
  // Where the reader came from is kept the same way, a host and a decoded path: another wiki's page
  // has the address its own links have, and any other path is escaped part by part.
  assert.equal(resolveSourceUrl('other.wiki.test/w/TikTok Live Fan Level'), 'https://other.wiki.test/w/TikTok%20Live%20Fan%20Level');
  assert.equal(resolveSourceUrl('other.wiki.test/w/schema:Movie:director:봉준호'), 'https://other.wiki.test/w/schema:Movie:director:%EB%B4%89%EC%A4%80%ED%98%B8');
  assert.equal(resolveSourceUrl('example.com/a b/c?d#e'), 'https://example.com/a%20b/c%3Fd%23e');
  assert.equal(resolveSourceUrl('example.com/'), 'https://example.com/');
  assert.equal(resolveSourceUrl('example.com'), 'https://example.com');
  // The page reads `revision`. `rev`, which these links sent until 2026-12-25, showed the latest.
  assert.equal(resolveRevisionUrl('https://wiki.test/w/Dev%20Page', 3), 'https://wiki.test/w/Dev%20Page?revision=3');
  assert.equal(resolveRevisionUrl('', 3), '');
});

// The engine's sources: what writes a page, and what runs in one. The admin bundle is built from
// app/assets, which is read; scripts/ and test/ ask for pages and write none.
const sources = execFileSync('git', ['ls-files', 'app', 'public/js'], { encoding: 'utf8' }).split('\n')
  .filter((file) => /\.(scala|html|js|jsx)$/.test(file) && !file.startsWith('public/js/babel/') && !file.endsWith('.min.js'));
// Without the lines that are a comment's: the history they tell quotes the old spellings.
const codeLines = (file) => fs.readFileSync(file, 'utf8').split('\n')
  .map((line, index) => ({ file, number: index + 1, line }))
  .filter(({ line }) => !/^\s*(\/\/|\*|\/\*|@\*|<!--)/.test(line));

// /w/ and then something computed: "/w/" + x, '/w/' + x, `/w/${x}`, s"/w/$x", /w/@x -- and the same
// with part of the name written out before it, "/w/schema:" + x, /w/User:@x. Not after a `?`: a name
// written out whole and a query computed is no name computed, and another site's /w/api.php?... is
// none of this wiki's addresses.
const computedAddress = /\/w\/[^"'`\s<>()?]*(?:["'`]\s*\+|\$\{|\$[A-Za-z_]|@[A-Za-z(])/;

test('the sources are read at all', () => {
  assert.ok(sources.includes('app/logics/wikis/PageNameUrl.scala') && sources.includes('public/js/AhaWiki.PageNameUrl.js'));
  assert.ok(sources.length > 300, String(sources.length));
  assert.match('location.href = "/w/" + name', computedAddress);
  assert.match("fetch('/w/' + name)", computedAddress);
  assert.match('const url = `${site}/w/${name}`', computedAddress);
  assert.match('s"https://$host/w/$name"', computedAddress);
  assert.match('<a href="/w/@name">', computedAddress);
  assert.match('<a href={"/w/schema:" + id}>', computedAddress);
  assert.match('<a href="/w/User:@(user.nickname)">', computedAddress);
  assert.doesNotMatch("go('/w/RecentChanges')", computedAddress);
  assert.doesNotMatch('uri.startsWith("/w/")', computedAddress);
  assert.doesNotMatch('fetch(`https://www.wikidata.org/w/api.php?titles=${encodeURIComponent(page)}`)', computedAddress);
});

test('whatever writes /w/ and a name after it spells the name with PageNameUrl.encode', () => {
  const byItself = sources.flatMap(codeLines)
    .filter(({ line }) => computedAddress.test(line) && !line.includes('PageNameUrl.encode('))
    .map(({ file, number, line }) => `${file}:${number}: ${line.trim().slice(0, 120)}`);
  assert.deepEqual(byItself, [], 'spell the name with PageNameUrl.encode (a script: window.AhaWiki.PageNameUrl.encode)');
});

test('the page route is given a name PageNameUrl.encode spelt, or one written out', () => {
  const asWritten = sources.flatMap(codeLines)
    .flatMap(({ file, number, line }) => [...line.matchAll(/routes\.Wiki\.view\(\s*([^,)]*)/g)].map(([, argument]) => ({ file, number, argument })))
    .filter(({ argument }) => !/^"[^"]*"$/.test(argument.trim()) && !argument.includes('PageNameUrl.encode('))
    .map(({ file, number, argument }) => `${file}:${number}: routes.Wiki.view(${argument}`);
  assert.deepEqual(asWritten, [], 'the route writes its name as it is given it: give it PageNameUrl.encode(name)');
});
