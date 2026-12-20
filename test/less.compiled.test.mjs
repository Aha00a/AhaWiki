// The repository commits each stylesheet twice: the .less that is edited and the .css the pages
// load. Nothing but discipline kept the second equal to the first -- a hand-edited .css passed
// every check and surfaced as a surprise diff on the next recompile, which is how kanban.css lost
// its sourceMappingURL line and adjacent.css came to hold a rule out of lessc's order. This
// compiles every stylesheet with the pinned lessc and compares bytes. less.less joined them on
// 2026-12-20, when its remote @import of Google Fonts went (scripts/less.mjs).
import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { assetsDir, compile, stylesheets } from '../scripts/less.mjs';

test('every committed stylesheet is what lessc makes of its .less', () => {
    // Compiled in a copy, not in place: the test must not rewrite the tree it is checking, and
    // the map's sources are relative to the output, so sources and output share a directory.
    const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'ahawiki-less-'));
    try {
        for (const file of fs.readdirSync(assetsDir).filter(file => file.endsWith('.less'))) {
            fs.copyFileSync(path.join(assetsDir, file), path.join(dir, file));
        }
        const stale = [];
        for (const name of stylesheets) {
            compile(name, dir);
            for (const extension of ['.css', '.css.map']) {
                const fresh = fs.readFileSync(path.join(dir, name + extension));
                const committed = fs.readFileSync(path.join(assetsDir, name + extension));
                if (!fresh.equals(committed)) stale.push(name + extension);
            }
        }
        assert.deepEqual(stale, [], `Committed stylesheets differ from what their .less compiles to:\n  ${stale.join('\n  ')}\n\n` +
            'Run `npm run less` and commit the result, or move the hand edit into the .less file.');
    } finally {
        fs.rmSync(dir, { recursive: true, force: true });
    }
});

test('the list covers every stylesheet, and none of them imports from elsewhere', () => {
    const compiled = fs.readdirSync(assetsDir)
        .filter(file => file.endsWith('.less') && !file.startsWith('_'))
        .map(file => file.slice(0, -'.less'.length));
    const unlisted = compiled.filter(name => !stylesheets.includes(name));
    assert.deepEqual(unlisted, [], `Stylesheets not listed in scripts/less.mjs: ${unlisted.join(', ')}`);

    // lessc fetches a remote @import url() and bakes the answer of the day into the .css, which is
    // how less.less came to serve Google's Latin-only TrueType files (scripts/vendor.mjs, fonts).
    for (const name of stylesheets) {
        // Without comments: less.less tells in one what it used to import, and keeps one commented out.
        // A line comment starts the line or follows a space, so an address's https:// stays.
        const source = fs.readFileSync(path.join(assetsDir, `${name}.less`), 'utf8')
            .replace(/\/\*[\s\S]*?\*\//g, '')
            .replace(/(^|\s)\/\/.*$/gm, '$1');
        assert.ok(!/@import\s+(?:\([^)]*\)\s*)?url\(/.test(source), `${name}.less has a remote @import; its output changes with the day -- serve the file from public/vendor/ instead`);
    }
});
