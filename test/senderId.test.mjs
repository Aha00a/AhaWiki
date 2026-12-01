// AhaWiki.SenderId.js: the id a save is sent with, made in one place.
//
// The page view, the editor and a Kanban board each sent it, and until 2026-12-01 each made it
// with a copy of the same code of its own. The server leaves the connection a save came from out
// of the `page.updated` it sends for that save, so the three have to make the same value -- the
// last test below fails when a copy comes back.
import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import vm from 'node:vm';

const source = fs.readFileSync('public/js/AhaWiki.SenderId.js', 'utf8');
const cookieName = 'ahaWikiEditorSenderId';
const tabKey = 'ahaWikiEditorTabSenderId';

// A window with a cookie jar and a sessionStorage. `blocked` makes one of them throw, as a
// browser does when a site's storage is turned off.
const boot = ({ cookie = '', session = {}, blocked = '' } = {}) => {
  const jar = { value: cookie };
  const document = {};
  Object.defineProperty(document, 'cookie', {
    get() { if (blocked === 'cookie') throw new Error('cookies are off'); return jar.value; },
    set(line) {
      if (blocked === 'cookie') throw new Error('cookies are off');
      const [pair] = line.split(';');
      const name = pair.slice(0, pair.indexOf('='));
      const kept = jar.value.split('; ').filter((one) => one && !one.startsWith(name + '='));
      jar.value = kept.concat(pair).join('; ');
    },
  });
  const sessionStorage = {
    getItem(key) { if (blocked === 'session') throw new Error('storage is off'); return key in session ? session[key] : null; },
    setItem(key, value) { if (blocked === 'session') throw new Error('storage is off'); session[key] = String(value); },
  };
  let next = 0;
  const window = { crypto: { randomUUID: () => 'id' + (++next) }, sessionStorage };
  const sandbox = { window, document };
  vm.createContext(sandbox);
  vm.runInContext(source, sandbox);
  return { get: () => window.AhaWiki.SenderId.get(), jar, session };
};

test('a new browser and tab get an id of two halves, and keep it', () => {
  const page = boot();
  const first = page.get();
  assert.match(first, /^id\d+:id\d+$/);
  assert.equal(page.get(), first);
  assert.match(page.jar.value, new RegExp(cookieName + '='));
  assert.equal(first.split(':')[1], page.session[tabKey]);
});

test('a browser that has its cookie keeps its half; a new tab gets a new one', () => {
  const page = boot({ cookie: 'other=1; ' + cookieName + '=browser-1' });
  const id = page.get();
  assert.equal(id.split(':')[0], 'browser-1');
  assert.equal(id.split(':')[1], page.session[tabKey]);
  assert.match(page.jar.value, /other=1/);
});

test('a tab keeps its half across a reload', () => {
  const page = boot({ cookie: cookieName + '=browser-1', session: { [tabKey]: 'tab-1' } });
  assert.equal(page.get(), 'browser-1:tab-1');
});

test('with sessionStorage off, the browser half is still the one kept', () => {
  const page = boot({ cookie: cookieName + '=browser-1', blocked: 'session' });
  const [browser, tab] = page.get().split(':');
  assert.equal(browser, 'browser-1');
  assert.ok(tab);
});

test('with cookies off, there is still an id', () => {
  const page = boot({ session: { [tabKey]: 'tab-1' }, blocked: 'cookie' });
  const [browser, tab] = page.get().split(':');
  assert.ok(browser);
  assert.equal(tab, 'tab-1');
});

test('no script but AhaWiki.SenderId.js makes the id: the cookie and the tab key are named only there', () => {
  const scripts = [];
  const walk = (dir) => fs.readdirSync(dir, { withFileTypes: true }).forEach((entry) => {
    const path = dir + '/' + entry.name;
    if (entry.isDirectory()) walk(path);
    else if (path.endsWith('.js')) scripts.push(path);
  });
  walk('public/js');
  const naming = scripts.filter((path) => {
    const text = fs.readFileSync(path, 'utf8');
    return text.includes(cookieName) || text.includes(tabKey);
  });
  assert.deepEqual(naming, ['public/js/AhaWiki.SenderId.js']);
});
