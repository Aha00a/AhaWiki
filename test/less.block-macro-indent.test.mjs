// Every block macro is drawn in `<div class="Macro BlockMacro Name">`, and one rule of wiki.less
// indents that box as the page's text is: `margin-left: var(--wiki-indent-body)`. A macro's own
// rule names it more specifically, so a `margin: 12px 0` there, written for the room above and
// below, takes the indent away as well and nothing says so: [[AroundThisDay]] stood 30px to the left of
// its section's text from the day it was written, 2026-10-24, to 2026-12-27.
//
// This reads the compiled wiki.css and fails for a macro's box whose own rule sets its left margin,
// unless it is listed below with the reason.
import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import path from 'node:path';
import { assetsDir } from '../scripts/less.mjs';

const macrosDir = path.join(assetsDir, '..', 'logics', 'wikis', 'macros');

// A box that has no indent, or its own, on purpose.
const setsItsLeftMarginOnPurpose = [
    { macro: 'InlineDays', because: 'a month page\'s days are sections of that page, headings and body, and what is in them has the indent' },
];

/** The block macros: the name each is drawn under is its object's, without `Macro`. */
const blockMacros = fs.readdirSync(macrosDir)
    .filter(file => file.startsWith('Macro') && fs.readFileSync(path.join(macrosDir, file), 'utf8').includes('override def isBlock: Boolean = true'))
    .map(file => file.slice('Macro'.length, -'.scala'.length));

/** `[selector, declaration]` for each rule that sets the left margin of a block macro's own box. */
function leftMargins(css, macros) {
    const found = [];
    for (const [, selectors, declarations] of css.replace(/\/\*[\s\S]*?\*\//g, '').matchAll(/([^{}]+)\{([^{}]*)\}/g)) {
        const left = declarations.split(';').map(declaration => declaration.trim()).filter(declaration => /^margin(-left|-inline(-start)?)?\s*:/.test(declaration));
        if (!left.length) continue;
        for (const selector of selectors.split(',').map(s => s.trim())) {
            // The box itself: the macro's name on the selector's last element, beside `Macro`, which
            // a list or a table inside it does not carry.
            const last = selector.split(/[\s>+~]+/).pop().replace(/:not\([^)]*\)/g, '');
            const macro = macros.find(name => last.split('.').includes(name) && last.split('.').includes('Macro'));
            if (macro) found.push({ macro, selector, declaration: left.join('; ') });
        }
    }
    return found;
}

test('a margin on the box is found, and one inside it or above it is not', () => {
    const css = `
        .a div.Macro.One { margin: 12px 0; }
        .a div.Macro.One { margin-top: 12px; margin-bottom: 12px; }
        .a div.Macro.One ul.One, .a div.Macro.One > p { margin: 0; }
        .a > .Macro.BlockMacro:not(.One) { margin-left: 30px; }
        .a .Macro.BlockMacro.Two { margin-left: 0; }`;
    assert.deepEqual(leftMargins(css, ['One', 'Two']).map(f => `${f.macro} ${f.declaration}`), ['One margin: 12px 0', 'Two margin-left: 0']);
});

test('a block macro keeps the indent of the page\'s text', () => {
    assert.ok(blockMacros.includes('AroundThisDay') && blockMacros.includes('InlineDays'), `the block macros are not found in ${macrosDir}`);
    const found = leftMargins(fs.readFileSync(path.join(assetsDir, 'wiki.css'), 'utf8'), blockMacros);
    const listed = setsItsLeftMarginOnPurpose.map(({ macro }) => macro);

    const unlisted = found.filter(({ macro }) => !listed.includes(macro)).map(({ selector, declaration }) => `${selector} { ${declaration} }`);
    assert.deepEqual(unlisted, [], `A block macro's own rule takes away the indent .Macro.BlockMacro gives it:\n  ${unlisted.join('\n  ')}\n\n`
        + 'Write margin-top and margin-bottom instead of margin. If the box is meant to have no indent, list it in\n'
        + 'test/less.block-macro-indent.test.mjs with the reason.');

    const gone = listed.filter(macro => !found.some(f => f.macro === macro));
    assert.deepEqual(gone, [], `Listed as setting its own left margin, and does not any more: ${gone.join(', ')}`);
});
