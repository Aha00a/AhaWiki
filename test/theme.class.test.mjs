// Which theme a page shows: the script app/views/_themeClass.scala.html writes inline into every
// page, run here as the template has it against a made-up window, and the admin UI's translation of
// it for Mantine (app/assets/js/admin/theme.js). The browser half -- Mantine actually repainting --
// is test/manual/admin-vendor/ with ?theme=dark, ?theme=light and ?theme=system.
import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import path from 'node:path';
import vm from 'node:vm';
import { rootDir } from '../scripts/lib/ahawiki.net.mjs';
import { createWikiThemeManager } from '../app/assets/js/admin/theme.js';

const KEY = 'ahawiki-theme';

// test/manual/lib/theme-class.js reads the script out of the template; the harness shares it.
const library = {};
vm.runInNewContext(fs.readFileSync(path.join(rootDir, 'test/manual/lib/theme-class.js'), 'utf8'), library);
const script = library.AhaWikiThemeClass.scriptOf(fs.readFileSync(path.join(rootDir, 'app/views/_themeClass.scala.html'), 'utf8'));

function fakeStorage(initial = {}, { blocked = false } = {}) {
    const map = new Map(Object.entries(initial));
    const guard = () => { if (blocked) throw new Error('storage is blocked'); };
    return {
        map,
        getItem: key => { guard(); return map.has(key) ? map.get(key) : null; },
        setItem: (key, value) => { guard(); map.set(key, String(value)); },
        removeItem: key => { guard(); map.delete(key); },
    };
}

/** A window whose system is dark or light, with the theme script run in it. */
function page({ stored, systemDark = false, blocked = false } = {}) {
    const storage = fakeStorage(stored ? { [KEY]: stored } : {}, { blocked });
    const classes = new Set();
    const mediaListeners = [];
    const media = {
        matches: systemDark,
        addEventListener: (type, listener) => { assert.equal(type, 'change'); mediaListeners.push(listener); },
    };
    const windowListeners = [];
    const window = {
        localStorage: storage,
        matchMedia: query => { assert.equal(query, '(prefers-color-scheme: dark)'); return media; },
        addEventListener: (type, listener) => { assert.equal(type, 'storage'); windowListeners.push(listener); },
        document: {
            documentElement: {
                classList: {
                    contains: name => classes.has(name),
                    toggle: (name, on) => { if (on) classes.add(name); else classes.delete(name); },
                },
            },
        },
    };
    window.window = window;
    vm.runInNewContext(script, window);
    return {
        storage,
        theme: window.AhaWikiTheme,
        classes: () => [...classes].sort(),
        setSystem: dark => { media.matches = dark; mediaListeners.forEach(listener => listener({ matches: dark })); },
        otherTab: (key, value) => {
            if (value === null) storage.map.delete(key); else storage.map.set(key, value);
            windowListeners.forEach(listener => listener({ key, newValue: value }));
        },
    };
}

test('with nothing chosen a page shows what the system shows', () => {
    assert.deepEqual(page({ systemDark: true }).classes(), ['theme-ahawiki-dark']);
    assert.deepEqual(page({ systemDark: false }).classes(), ['theme-ahawiki-light']);
});

test('a choice outranks the system, and an unknown value is no choice', () => {
    assert.deepEqual(page({ stored: 'ahawiki-light', systemDark: true }).classes(), ['theme-ahawiki-light']);
    assert.deepEqual(page({ stored: 'ahawiki-dark', systemDark: false }).classes(), ['theme-ahawiki-dark']);
    assert.deepEqual(page({ stored: 'solarized', systemDark: true }).classes(), ['theme-ahawiki-dark']);
});

test('a page with nothing chosen goes with the system when it changes; one with a choice does not', () => {
    const following = page({ systemDark: false });
    const seen = [];
    following.theme.onChange((theme, cause) => seen.push([theme, cause]));
    following.setSystem(true);
    assert.deepEqual(following.classes(), ['theme-ahawiki-dark']);
    assert.deepEqual(seen, [['ahawiki-dark', 'system']]);

    const chosen = page({ stored: 'ahawiki-light', systemDark: false });
    chosen.setSystem(true);
    assert.deepEqual(chosen.classes(), ['theme-ahawiki-light']);
});

test('choosing what the system does not show keeps the choice', () => {
    const subject = page({ systemDark: false });
    subject.theme.choose('ahawiki-dark');
    assert.equal(subject.storage.map.get(KEY), 'ahawiki-dark');
    assert.deepEqual(subject.classes(), ['theme-ahawiki-dark']);
    subject.setSystem(true);
    subject.setSystem(false);
    assert.deepEqual(subject.classes(), ['theme-ahawiki-dark'], 'a kept choice does not follow the system');
});

test('choosing what the system shows drops the choice, and the page follows the system again', () => {
    const subject = page({ stored: 'ahawiki-dark', systemDark: false });
    subject.theme.choose('ahawiki-light');
    assert.equal(subject.storage.map.has(KEY), false);
    assert.deepEqual(subject.classes(), ['theme-ahawiki-light']);
    subject.setSystem(true);
    assert.deepEqual(subject.classes(), ['theme-ahawiki-dark']);
});

test('the toggle flips what is shown, whatever was stored', () => {
    // What _base.scala.html's toggle does on a click.
    const flip = subject => subject.theme.choose(subject.theme.shown() === subject.theme.dark ? subject.theme.light : subject.theme.dark);
    const subject = page({ systemDark: true });
    flip(subject);
    assert.deepEqual(subject.classes(), ['theme-ahawiki-light']);
    assert.equal(subject.storage.map.get(KEY), 'ahawiki-light');
    flip(subject);
    assert.deepEqual(subject.classes(), ['theme-ahawiki-dark']);
    assert.equal(subject.storage.map.has(KEY), false);
});

test('a choice made in another tab arrives, and taking it away there follows the system here', () => {
    const subject = page({ systemDark: true });
    const seen = [];
    subject.theme.onChange((theme, cause) => seen.push([theme, cause]));
    subject.otherTab(KEY, 'ahawiki-light');
    assert.deepEqual(subject.classes(), ['theme-ahawiki-light']);
    subject.otherTab('ahawiki-hue-oklch', '120');
    subject.otherTab(KEY, null);
    assert.deepEqual(subject.classes(), ['theme-ahawiki-dark']);
    assert.deepEqual(seen, [['ahawiki-light', 'storage'], ['ahawiki-dark', 'storage']]);
});

test('blocked storage shows the system and still takes a choice for the page', () => {
    const subject = page({ systemDark: true, blocked: true });
    assert.deepEqual(subject.classes(), ['theme-ahawiki-dark']);
    assert.doesNotThrow(() => subject.theme.choose('ahawiki-light'));
    assert.deepEqual(subject.classes(), ['theme-ahawiki-light']);
});

test('a listener taken off hears nothing more', () => {
    const subject = page({ systemDark: false });
    const seen = [];
    const off = subject.theme.onChange(theme => seen.push(theme));
    off();
    subject.setSystem(true);
    assert.deepEqual(seen, []);
});

// The admin UI's Mantine manager over the same script.
const admin = options => {
    const subject = page(options);
    return { ...subject, manager: createWikiThemeManager({ theme: subject.theme }) };
};

test('admin: a page that follows the system is Mantine\'s auto; a choice is its scheme', () => {
    assert.equal(admin({ systemDark: true }).manager.get(), 'auto');
    assert.equal(admin({ stored: 'ahawiki-dark' }).manager.get(), 'dark');
    assert.equal(admin({ stored: 'ahawiki-light', systemDark: true }).manager.get(), 'light');
});

test('admin: setting goes through the same choice, and clearing follows the system', () => {
    const subject = admin({ systemDark: false });
    subject.manager.set('dark');
    assert.equal(subject.storage.map.get(KEY), 'ahawiki-dark');
    assert.deepEqual(subject.classes(), ['theme-ahawiki-dark']);
    subject.manager.set('light');
    assert.equal(subject.storage.map.has(KEY), false, 'the system is light, so light is no choice');
    subject.manager.set('dark');
    subject.manager.clear();
    assert.equal(subject.storage.map.has(KEY), false);
    assert.deepEqual(subject.classes(), ['theme-ahawiki-light']);
    subject.manager.set('dark');
    subject.manager.set('auto');
    assert.equal(subject.storage.map.has(KEY), false);
});

test('admin: Mantine hears the system and other tabs, not its own choices, until it unsubscribes', () => {
    const subject = admin({ systemDark: false });
    const seen = [];
    subject.manager.subscribe(scheme => seen.push(scheme));
    subject.manager.set('dark');
    subject.manager.set('light');
    subject.setSystem(true);
    subject.otherTab(KEY, 'ahawiki-light');
    assert.deepEqual(seen, ['auto', 'light']);
    subject.manager.unsubscribe();
    subject.otherTab(KEY, null);
    assert.deepEqual(seen, ['auto', 'light']);
});
