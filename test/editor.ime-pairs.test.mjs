import assert from 'node:assert/strict';
import fs from 'node:fs';
import test from 'node:test';
import vm from 'node:vm';

/**
 * Closing a pair when an input method has taken the key.
 *
 * Then the keydown says `Process` and not which character is coming. Until 2026-12-13 the editor
 * guessed it from the key's place -- the key right of L writes `'` -- and put the closing `'` in
 * before the input method wrote anything. On the 두벌식 layout that is right. On 세벌식 390 that
 * key is the initial ㅌ, so every word starting with ㅌ came out as `ㅌ'`.
 *
 * Now nothing is guessed: the pair is closed after the input method has written its character,
 * and only if that character opens a pair.
 */

function loadEditor() {
    const sandbox = { window: {}, setTimeout, clearTimeout };
    vm.runInNewContext(fs.readFileSync('public/js/AhaWiki.Editor.js', 'utf8'), sandbox);
    return sandbox.window.AhaWiki.Editor;
}

/** Just enough CodeMirror: one line, offsets in and out, keydown and inputRead. */
function fakeCodeMirror(text, from, to = from) {
    const state = { value: text, from, to };
    const handlers = { keydown: [], inputRead: [] };
    const cm = {
        state,
        getDoc: () => doc,
        getValue: () => state.value,
        indexFromPos: (pos) => pos,
        posFromIndex: (index) => index,
        focus: () => {},
        on: (type, handler) => { if (handlers[type]) handlers[type].push(handler); },
        /** The key goes down; nothing is written yet. */
        press(event) { handlers.keydown.forEach((handler) => handler(cm, event)); },
        /** The input method writes `text` over the selection, as CodeMirror reports a typed one. */
        write(text, origin = '+input') {
            const removed = state.value.substring(state.from, state.to);
            state.value = state.value.substring(0, state.from) + text + state.value.substring(state.to);
            const change = { from: state.from, to: state.from + text.length, text: [text], removed: [removed], origin };
            state.from = state.to = state.from + text.length;
            handlers.inputRead.forEach((handler) => handler(cm, change));
        },
    };
    const doc = {
        getValue: () => state.value,
        getCursor: (which) => (which === 'to' ? state.to : state.from),
        setValue: (next) => { state.value = next; },
        setSelection: (a, b) => { state.from = a; state.to = b; },
    };
    return cm;
}

const taken = (code) => ({
    key: 'Process', code, shiftKey: false, isComposing: false, defaultPrevented: false,
    preventDefault() { this.defaultPrevented = true; },
});

function editorOn(text, from, to) {
    const editor = loadEditor();
    const cm = fakeCodeMirror(text, from, to);
    editor.addCodeMirrorEventListener(cm);
    return cm;
}

test('세벌식 390: the key at the quote place writes ㅌ, and nothing is added to it', () => {
    const cm = editorOn('가나 ', 3);
    cm.press(taken('Quote'));
    assert.equal(cm.state.value, '가나 ', 'nothing may be written before the input method writes');
    cm.write('ㅌ', '*compose');
    assert.equal(cm.state.value, '가나 ㅌ');
});

test('세벌식 390: ㅌ over a selection replaces it, as any letter does', () => {
    const cm = editorOn('abc def', 4, 7);
    cm.press(taken('Quote'));
    cm.write('ㅌ', '*compose');
    assert.equal(cm.state.value, 'abc ㅌ');
});

test("두벌식: the input method writes ' and the editor closes it", () => {
    const cm = editorOn('가나 ', 3);
    cm.press(taken('Quote'));
    cm.write("'");
    assert.equal(cm.state.value, "가나 ''");
    assert.equal(cm.state.from, 4);
});

test("두벌식: ' over a selection wraps it", () => {
    const cm = editorOn('abc def', 4, 7);
    cm.press(taken('Quote'));
    cm.write("'");
    assert.equal(cm.state.value, "abc 'def'");
    assert.deepEqual([cm.state.from, cm.state.to], [5, 8]);
});

test("세벌식 390: ' is Shift+H there, and is closed by what was written, not by where the key is", () => {
    const cm = editorOn('', 0);
    cm.press({ ...taken('KeyH'), shiftKey: true });
    cm.write("'");
    assert.equal(cm.state.value, "''");
});

test('a bracket written by the input method gets the bracket rules too', () => {
    // Two brackets typed: `[[]]`. Until 2026-12-13 an input method's third went in as a plain
    // pair, `[[[]]]`, because the block rule could not tell a guessed bracket from a real one.
    const cm = editorOn('[[]]', 2);
    cm.press(taken('BracketLeft'));
    cm.write('[');
    assert.equal(cm.state.value, '[[[#!\n]]]');
});

test('a character typed with no input method is not closed twice', () => {
    const cm = editorOn('', 0);
    const keydown = { ...taken('Quote'), key: "'" };
    cm.press(keydown);
    assert.equal(cm.state.value, "''", 'the keydown closes it');
    assert.equal(keydown.defaultPrevented, true, 'and so nothing is written after it');
});

test('a paste is left as it was pasted', () => {
    const cm = editorOn('', 0);
    cm.press(taken('KeyV'));
    cm.write('(', 'paste');
    assert.equal(cm.state.value, '(');
});
