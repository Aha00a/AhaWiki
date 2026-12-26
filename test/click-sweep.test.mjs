// scripts/click-sweep.mjs says whether everything on a site's pages that is there to be pressed
// can be, and its exit status is what a person who did not read the output goes by. What is
// tested here is the half that needs no browser: that a run in which nothing was asked is not
// called clean, that the same fault on forty pages is told once, and that following links does
// not go round or past its limit. The asking itself needs a browser; the harnesses
// test/manual/contents-float and table-sticky ask it by the same file the script does.
import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import path from 'node:path';
import vm from 'node:vm';
import { fileURLToPath } from 'node:url';
import { inPage } from '../scripts/lib/in-page.mjs';
import { checkoutFileFor } from '../scripts/lib/in-place-of-site.mjs';
import { bytesReceived, exitStatus, kindOf, linesOf, phoneFaults, reportLines, summarise, toFollow, unpressable } from '../scripts/lib/click-sweep.mjs';

const rootDir = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');

/** A page that was asked; `found` is what a test is about. */
const asked = (pagePath, found = [], counts = {}) => ({
  path: pagePath, asked: { blockLinks: 10, floatLinks: 5, buttons: 3, ...counts }, found, follow: [],
});
const underATable = { kind: 'floatLink', what: 'Section 2', under: 'div.InterpreterRenderMetaWrapper.Table.fitsPage', where: 'div.toc' };
const dead = { kind: 'blockLink', what: 'CreativeWork', under: 'div.HeadingWrapper', where: 'Markdown' };
const hidden = { kind: 'button', what: 'Edit', under: 'a.homeLink', where: 'Slide' };

test('the function sent to the page is an expression on its own, and takes the prefix it follows', () => {
  const expression = inPage(unpressable, '/w/schema:');
  assert.doesNotThrow(() => new vm.Script(expression));
  assert.ok(expression.endsWith('("/w/schema:")'));
});

test('the page is asked by the file the harnesses ask by', () => {
  // The script reads it from where the harnesses load it; were it to move, each would go on
  // asking its own copy.
  const question = path.join(rootDir, 'test', 'manual', 'lib', 'floating-box.js');
  assert.ok(fs.existsSync(question));
  const source = fs.readFileSync(question, 'utf8');
  for (const name of ['whatIsOver', 'namedForAReport', 'linksUnderSomething', 'pressedAt', 'pressAt', 'isDrawn', 'wordsOf']) assert.ok(source.includes(`window.${name} = `), name);
  assert.ok(fs.readFileSync(path.join(rootDir, 'scripts', 'click-sweep.mjs'), 'utf8').includes("'test', 'manual', 'lib', 'floating-box.js'"));
  // phone-layout asks how high a button takes a press, as --measure does.
  for (const harness of ['contents-float', 'table-sticky', 'phone-layout']) {
    assert.ok(fs.readFileSync(path.join(rootDir, 'test', 'manual', harness, 'index.html'), 'utf8').includes('../lib/floating-box.js'), harness);
  }
});

test('a page says one line for each thing that cannot be pressed, and what lies over it', () => {
  assert.deepEqual(linesOf(asked('/w/A')), []);
  assert.deepEqual(linesOf(asked('/w/A', [underATable, hidden])), [
    'link «Section 2» in div.toc is under div.InterpreterRenderMetaWrapper.Table.fitsPage',
    'button «Edit» in Slide is under a.homeLink',
  ]);
  assert.deepEqual(linesOf({ path: '/w/Gone', error: 'HTTP 404' }), ['HTTP 404']);
});

test('the summary counts what was asked and what cannot be pressed, by kind', () => {
  const s = summarise([asked('/w/A'), asked('/w/B', [underATable, underATable, dead]), asked('/w/C', [hidden]), { path: '/w/Gone', error: 'HTTP 404' }]);
  assert.equal(s.pages, 4);
  assert.equal(s.withFaults, 2);
  assert.deepEqual(s.asked, { blockLinks: 30, floatLinks: 15, buttons: 9 });
  assert.deepEqual(s.unpressable, { blockLinks: 1, floatLinks: 2, buttons: 1 });
  assert.deepEqual(s.notAsked.map((r) => r.path), ['/w/Gone']);
});

test('the same fault on many pages is told once, with how many and where', () => {
  const pages = ['/w/A', '/w/B', '/w/C', '/w/D', '/w/E'].map((p) => asked(p, [underATable, underATable]));
  const s = summarise([...pages, asked('/w/F', [hidden])]);
  assert.deepEqual(s.faults.map((f) => [f.count, f.pages.length]), [[10, 5], [1, 1]]);
  const lines = reportLines(s);
  assert.equal(lines[0], '6 pages, 6 with something that cannot be pressed');
  assert.ok(lines.includes('  10 links in div.toc under div.InterpreterRenderMetaWrapper.Table.fitsPage, on 5 pages: /w/A, /w/B, /w/C, and 2 more'), lines.join('\n'));
  assert.ok(lines.includes('  1 button in Slide under a.homeLink, on 1 page: /w/F'));
});

test('two pages with the same fault are one fault, whatever each calls its own elements', () => {
  assert.equal(kindOf('div#board.Interpreter.InterpreterKanban'), 'div.Interpreter.InterpreterKanban');
  assert.equal(kindOf('div.class_5dd190321e3ef4f35be0e7f2f92e039f.Interpreter'), 'div.Interpreter');
  assert.equal(kindOf('div.HeadingWrapperCountry-Of-Origin'), 'div.HeadingWrapper…');
  assert.equal(kindOf('div.wikiContent.PageKR'), 'div.wikiContent.Page…');
  assert.equal(kindOf('div.InterpreterRenderMetaWrapper.Table.fitsPage'), 'div.InterpreterRenderMetaWrapper.Table.fitsPage');
  const under = (name) => ({ kind: 'blockLink', what: 'a', under: name, where: 'Markdown' });
  const s = summarise([asked('/w/A', [under('div.HeadingWrapperCountry-Of-Origin')]), asked('/w/B', [under('div.HeadingWrapperFinancial-Incentive')])]);
  assert.deepEqual(s.faults.map((f) => [f.count, f.pages.length, f.under]), [[2, 2, 'div.HeadingWrapper…']]);
});

test('the exit status is clean only when pages were asked and nothing was found', () => {
  assert.equal(exitStatus(summarise([asked('/w/A'), asked('/w/B')])), 0);
  assert.equal(exitStatus(summarise([asked('/w/A'), asked('/w/B', [dead])])), 1);
  // A page that could not be asked is not a page where everything can be pressed.
  assert.equal(exitStatus(summarise([asked('/w/A'), { path: '/w/Gone', error: 'HTTP 404' }])), 1);
  // And a run that asked nothing -- every page an error page, as on a wiki that has banned the
  // sweep -- found nothing either way.
  assert.equal(exitStatus(summarise([{ path: '/w/Gone', error: 'HTTP 403' }])), 2);
  assert.equal(exitStatus(summarise([])), 2);
});

test('a clean run says so in numbers, and a page is named as a person reads it', () => {
  const lines = reportLines(summarise([asked('/w/A'), asked('/w/B')]));
  assert.deepEqual(lines, [
    '2 pages, 0 with something that cannot be pressed',
    '  links in blocks: 20 asked, 0 cannot be pressed',
    '  links in boxes that float: 10 asked, 0 cannot be pressed',
    '  buttons: 6 asked, 0 cannot be pressed',
  ]);
  const named = reportLines(summarise([asked('/w/%ED%95%9C%EA%B8%80', [dead]), { path: '/w/Gone', error: 'HTTP 404' }]), (p) => decodeURIComponent(p));
  assert.equal(named[0], '2 pages, 1 with something that cannot be pressed, 1 not asked');
  assert.ok(named.some((line) => line.endsWith('on 1 page: /w/한글')));
  assert.ok(named.includes('  /w/Gone: HTTP 404'));
});

test('--checkout answers what /public/ serves from public/ or, for a stylesheet, from app/assets', () => {
  const here = new Set(['public/js/js.js', 'app/assets/wiki.css', 'app/assets/wiki.css.map', 'public/vendor/a b.js']);
  const exists = (file) => here.has(file);
  assert.equal(checkoutFileFor('/public/js/js.js', exists), 'public/js/js.js');
  assert.equal(checkoutFileFor('/public/wiki.css', exists), 'app/assets/wiki.css');
  assert.equal(checkoutFileFor('/assets/wiki.css.map', exists), 'app/assets/wiki.css.map');
  assert.equal(checkoutFileFor('/public/vendor/a%20b.js', exists), 'public/vendor/a b.js', 'a name as the page spells it');
  // What this checkout has not got is the site's: a picture, an upload, a page.
  assert.equal(checkoutFileFor('/public/img/logo.png', exists), null);
  assert.equal(checkoutFileFor('/w/FrontPage', exists), null);
  assert.equal(checkoutFileFor('/api/pageNames', exists), null);
  // Nothing outside the two directories, however the path is spelt.
  assert.equal(checkoutFileFor('/public/../AGENTS.md', () => true), null);
  assert.equal(checkoutFileFor('/public/js/%2e%2e/%2e%2e/AGENTS.md', () => true), null);
  assert.equal(checkoutFileFor('/public/js//js.js', () => true), null);
  assert.equal(checkoutFileFor('/public/%E0%A4%A', () => true), null, 'a spelling that is not a name');
});

// --measure: what a phone gets wrong, on a page that was measured in a phone's window.
const measured = (pagePath, found = [], smallText = [], bytes = { all: 300 * 1024, offOrigin: 0, requests: 20 }) => ({
  ...asked(pagePath), phone: { asked: { fields: 2, targets: 6 }, found, smallText }, bytes,
});
const smallField = { kind: 'field', what: 'Limit', where: 'input#limit', detail: '13px' };
const lowButton = { kind: 'target', what: 'Toggle', where: 'button.tocToggle', detail: '15x14', instead: 'below it, a.headingNumber' };
const wide = { kind: 'wider', what: '', where: 'img#shot', detail: 'reaches 674px of a 674px page in a 360px window' };

test('the measuring function sent to the page is an expression on its own', () => {
  assert.doesNotThrow(() => new vm.Script(inPage(phoneFaults)));
});

test('a measured page says one line for each thing a phone gets wrong, after what cannot be pressed', () => {
  assert.deepEqual(linesOf(measured('/w/A')), []);
  assert.deepEqual(linesOf({ ...measured('/w/A', [smallField, lowButton, wide]), found: [dead] }), [
    'link «CreativeWork» in Markdown is under div.HeadingWrapper',
    'field «Limit» input#limit has 13px text, under 16px',
    '«Toggle» button.tocToggle is 15x14, and a press under 24px high goes below it, a.headingNumber',
    'img#shot sticks out of the window: it reaches 674px of a 674px page in a 360px window',
  ]);
});

test('a phone\'s faults are counted apart, and the same one on many pages is told once', () => {
  const s = summarise([measured('/w/A', [smallField]), measured('/w/B', [smallField, lowButton]), measured('/w/C', [], [{ where: 'small', size: 11, count: 3 }]), asked('/w/D')]);
  assert.equal(s.withFaults, 0, 'nothing that cannot be pressed');
  assert.equal(s.phone.pages, 3, 'a page asked without --measure is not counted as measured');
  assert.equal(s.phone.withFaults, 2);
  assert.deepEqual(s.phone.asked, { fields: 6, targets: 18 });
  assert.deepEqual([s.phone.wider, s.phone.smallFields, s.phone.smallTargets], [0, 2, 1]);
  assert.deepEqual(s.phone.faults.map((f) => [f.kind, f.where, f.count, f.pages.length]), [['field', 'input', 2, 2], ['target', 'button.tocToggle', 1, 1]]);
  assert.equal(summarise([asked('/w/A')]).phone, null, 'a run without --measure has no phone summary');
});

test('a phone\'s fault fails the run; small text and bytes do not', () => {
  assert.equal(exitStatus(summarise([measured('/w/A'), measured('/w/B', [lowButton])])), 1);
  assert.equal(exitStatus(summarise([measured('/w/A', [], [{ where: 'small', size: 11, count: 9 }], { all: 5e6, offOrigin: 4e6, requests: 90 })])), 0);
});

test('the report says what a phone gets wrong, the small text, and what a first visit received', () => {
  const lines = reportLines(summarise([
    measured('/w/A', [smallField], [{ where: 'small', size: 11, count: 2 }], { all: 400 * 1024, offOrigin: 130 * 1024, requests: 30 }),
    measured('/w/B', [smallField], [], { all: 200 * 1024, offOrigin: 0, requests: 10 }),
    measured('/w/C', [], [], { all: 300 * 1024, offOrigin: 0, requests: 20 }),
  ]));
  for (const line of [
    "in a phone's window: 2 of 3 pages with something a phone gets wrong",
    '  pages wider than the window: 0',
    '  fields: 6 asked, 2 with text under 16px',
    '  buttons and fields: 18 asked, 0 taking a press under 24px high',
    '  2 fields input with text under 16px, on 2 pages: /w/A, /w/B',
    'text under 12px, which no rule forbids yet (wiki page Dev Less), on 1 page, the most first',
    '  2 in small at 11px, on 1 page',
    'received on a first visit, before anything is scrolled: 300kB the median page; the most',
    '  400kB /w/A, 130kB of it from other sites',
    '  200kB /w/B',
  ]) assert.ok(lines.includes(line), `${line}\n---\n${lines.join('\n')}`);
});

test('the bytes a page received are what came over the wire, and what came from elsewhere is told apart', () => {
  const events = [
    { method: 'Network.requestWillBeSent', params: { requestId: '1', request: { url: 'https://ahawiki.net/w/A' } } },
    { method: 'Network.requestWillBeSent', params: { requestId: '2', request: { url: 'https://fonts.gstatic.com/s/notosans/x.ttf' } } },
    { method: 'Network.requestWillBeSent', params: { requestId: '3', request: { url: 'https://ahawiki.net.example/trick.js' } } },
    { method: 'Network.requestWillBeSent', params: { requestId: '4', request: { url: 'https://ahawiki.net/public/js/js.js' } } },
    { method: 'Network.loadingFinished', params: { requestId: '1', encodedDataLength: 1000 } },
    { method: 'Network.loadingFinished', params: { requestId: '2', encodedDataLength: 200 } },
    { method: 'Network.loadingFinished', params: { requestId: '3', encodedDataLength: 30 } },
    // One still loading is not counted.
  ];
  assert.deepEqual(bytesReceived(events, 'https://ahawiki.net'), { all: 1230, offOrigin: 230, requests: 3 });
});

test('following takes each page once, and no more than there is room for', () => {
  const seen = new Set(['/w/schema:Schema']);
  assert.deepEqual(toFollow(['/w/schema:Movie', '/w/schema:Schema', '/w/schema:Book', '/w/schema:Movie'], seen, 10), ['/w/schema:Movie', '/w/schema:Book']);
  assert.deepEqual(toFollow(['/w/schema:Movie', '/w/schema:Person'], seen, 10), ['/w/schema:Person'], 'one asked already is not asked again');
  assert.deepEqual(toFollow(['/w/schema:A', '/w/schema:B', '/w/schema:C'], seen, 2), ['/w/schema:A', '/w/schema:B']);
  assert.ok(!seen.has('/w/schema:C'), 'what there was no room for is not marked as taken');
  assert.deepEqual(toFollow(['/w/schema:C'], seen, 0), []);
});
