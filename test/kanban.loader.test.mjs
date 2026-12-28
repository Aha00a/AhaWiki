// AhaWiki.KanbanLoader.js fetches AhaWiki.Kanban.js only for a page with a board, and Sortable, which
// the board script uses as it starts, before it. Until 2026-11-08 every page carried the 238 KB board
// script, and until 2026-12-18 Sortable.
//
// It also takes from <html> the word that boards are to come, by which the stylesheet shows a
// board's place and not its source text (kanban.less): when the boards are drawn, when there is
// none, and when the board script does not come, since the text is then all there is to read.
import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import vm from 'node:vm';

const scriptLoader = fs.readFileSync('public/js/AhaWiki.ScriptLoader.js', 'utf8');
const kanbanLoader = fs.readFileSync('public/js/AhaWiki.KanbanLoader.js', 'utf8');
const libraryUrl = '/public/js/AhaWiki.Kanban.js?v=digest';
const sortableUrl = '/public/vendor/sortablejs/Sortable.min.js?v=digest';
const settled = () => new Promise((resolve) => setImmediate(resolve));

const page = ({ hasBoard }) => {
  const appended = [];
  let onReady = null;
  const board = { className: 'InterpreterKanban' };
  // What _base.scala.html writes on <html> before the page's text.
  const toCome = new Set(['boardsToCome']);
  const documentObj = {
    documentElement: { classList: { remove: (name) => toCome.delete(name) } },
    currentScript: { dataset: { library: libraryUrl, sortable: sortableUrl } },
    addEventListener: (evt, cb) => { if (evt === 'DOMContentLoaded') onReady = cb; },
    querySelector: (selector) => (hasBoard && selector === '.InterpreterKanban' ? board : null),
    createElement: () => ({}),
    head: { append: (script) => appended.push(script) },
  };
  const sandbox = { window: {}, document: documentObj, Map, Promise, Error };
  vm.createContext(sandbox);
  vm.runInContext(scriptLoader, sandbox);
  vm.runInContext(kanbanLoader, sandbox);
  return { sandbox, appended, ready: () => onReady(), boardsToCome: () => toCome.has('boardsToCome') };
};

test('a page without a board fetches neither', async () => {
  const { appended, ready, boardsToCome } = page({ hasBoard: false });
  assert.equal(boardsToCome(), true);
  await ready();
  assert.equal(appended.length, 0);
  assert.equal(boardsToCome(), false, 'and no board is to come');
});

test('a page with a board fetches it once, and hands the scope to the real initAll', async () => {
  const { sandbox, appended, ready, boardsToCome } = page({ hasBoard: true });
  const done = ready();
  const again = sandbox.window.AhaWiki.Kanban.initAll(sandbox.document);
  assert.deepEqual(appended.map((script) => script.src), [sortableUrl], 'the board script waits for it');
  appended[0].onload();
  await settled();
  assert.deepEqual(appended.map((script) => script.src), [sortableUrl, libraryUrl], 'asked twice, fetched once');

  const scopes = [];
  sandbox.window.AhaWiki.Kanban = { initAll: (scope) => scopes.push(scope) };
  assert.equal(boardsToCome(), true, 'the boards are to come until they are drawn');
  appended[1].onload();
  await Promise.all([done, again]);
  assert.deepEqual(scopes, [sandbox.document, sandbox.document]);
  assert.equal(boardsToCome(), false, 'and from then on each hides its own text');
});

test('a board script that never replaces the loader does not send it round in a loop', async () => {
  const { appended, ready } = page({ hasBoard: true });
  const done = ready();
  appended[0].onload();
  await settled();
  appended[1].onload();
  await done;
});

test('a board script that fails to load rejects rather than hangs, and its page shows the text', async () => {
  const { sandbox, appended, ready, boardsToCome } = page({ hasBoard: true });
  const done = ready();
  const asked = sandbox.window.AhaWiki.Kanban.initAll(sandbox.document);
  appended[0].onload();
  await settled();
  appended[1].onerror();
  await assert.rejects(asked, /did not load/);
  await done;
  assert.equal(boardsToCome(), false, 'no board is to come: the text is all there is to read');
});
