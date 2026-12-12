(() => {
    const openClose = [
        {open: '(', close: ')'},
        {open: '{', close: '}'},
        {open: '[', close: ']'},
        {open: '"', close: '"'},
        {open: "'", close: "'"},
        {open: '`', close: '`'},
    ];

    function replaceRange(value, start, end, text) {
        return value.substring(0, start) + text + value.substring(end);
    }

    // A keydown that does not say which character is coming: an input method has taken the key
    // (`Process`), or a phone's keyboard does not tell (`Unidentified`, or nothing).
    //
    // Until 2026-12-13 the character was guessed from the key's place (`code`): the key right of
    // L was taken to write `'`, and the closing `'` went in before the input method wrote
    // anything. That is the 두벌식 layout. On 세벌식 390 the same key is the initial ㅌ, so a word
    // starting with ㅌ came out as `ㅌ'`. A place says nothing about what a layout writes there, so
    // nothing is guessed now: the keydown is noted, and the pair is closed after the input method
    // has written -- `closeAfterWrite` below -- and only if what it wrote opens a pair.
    function keyIsUnknown(key) {
        return key === 'Process' || key === 'Unidentified' || key === '';
    }

    function opensPair(text) {
        return openClose.some(({ open }) => open === text);
    }

    /**
     * What the rules make of `written`, a character the input method wrote after a keydown that
     * did not say what it would be. `before` is the text and selection at that keydown; `now` the
     * text after the write. Null when the write is not one character that opens a pair, or when
     * `now` is not `before` with that character in it -- something else happened in between, such
     * as a syllable being committed, and the rules would be applied to the wrong text.
     *
     * The character may have replaced the selection, or gone in at either end of it: an input
     * method sometimes drops a textarea's selection before the keydown.
     */
    function closeAfterWrite(before, now, written) {
        if (!before || !opensPair(written))
            return null;
        const { value, start, end } = before;
        const head = value.substring(0, start);
        const selected = value.substring(start, end);
        const tail = value.substring(end);
        const shapes = [head + written + tail, head + written + selected + tail, head + selected + written + tail];
        if (shapes.indexOf(now) === -1)
            return null;
        const result = applyEditorRule({ value, selectionStart: start, selectionEnd: end, key: written, shiftKey: false, isComposing: false });
        return result.handled ? result : null;
    }

    function applyEditorRule({value, selectionStart, selectionEnd, key, shiftKey, isComposing}) {
        const selected = value.substring(selectionStart, selectionEnd);

        if (key === 'Tab') {
            if (selectionStart === 0 || value.length === selectionStart)
                return { handled: false };

            const lastNewlineIndex = selectionStart === 0 ? -1 : value.lastIndexOf('\n', selectionStart - 1);
            const lineEnd = value.indexOf('\n', selectionStart) === -1 ? value.length : value.indexOf('\n', selectionStart);
            const currentLine = value.substring(lastNewlineIndex + 1, lineEnd);
            const listPattern = /^\s+(?:[*-]|(?:\d+|[a-zA-Z]+|[ivxIVX]+|[가나다라마바사아자차카타파하]+|[ㄱㄴㄷㄹㅁㅂㅅㅇㅈㅊㅋㅌㅍㅎ]+)\.)\s/;
            if (listPattern.test(currentLine)) {
                const lineStart = lastNewlineIndex + 1;
                const indentation = currentLine.match(/^[\t ]*/)[0];
                if (shiftKey) {
                    if (!indentation.length)
                        return { handled: true };
                    const newValue = replaceRange(value, lineStart, lineStart + 1, '');
                    const newPos = Math.max(lineStart, selectionStart - 1);
                    return {
                        handled: true,
                        value: newValue,
                        selectionStart: newPos,
                        selectionEnd: newPos,
                    };
                }

                const insertText = indentation[0] === '\t' ? '\t' : ' ';
                const newValue = replaceRange(value, lineStart, lineStart, insertText);
                const newPos = selectionStart + 1;
                return {
                    handled: true,
                    value: newValue,
                    selectionStart: newPos,
                    selectionEnd: newPos,
                };
            }

            const newValue = replaceRange(value, selectionStart, selectionEnd, '\t');
            const newPos = selectionStart + 1;
            return {
                handled: true,
                value: newValue,
                selectionStart: newPos,
                selectionEnd: newPos,
            };
        }

        if (key === 'Enter' && !isComposing) {
            const lastNewlineIndex = selectionStart === 0 ? -1 : value.lastIndexOf('\n', selectionStart - 1);
            const lineStart = lastNewlineIndex + 1;
            const linePrefix = value.substring(lineStart, selectionStart);
            const listMatch = linePrefix.match(/^(\s*)([*-]|(?:[a-zA-Z]+|\d+|[가나다라마바사아자차카타파하]+|[ㄱㄴㄷㄹㅁㅂㅅㅇㅈㅊㅋㅌㅍㅎ]+)\.)\s/);
            if (listMatch) {
                const prefix = listMatch[1] + listMatch[2] + ' ';
                const insertText = '\n' + prefix;
                const newValue = replaceRange(value, selectionStart, selectionEnd, insertText);
                const newPos = selectionStart + insertText.length;
                return {
                    handled: true,
                    value: newValue,
                    selectionStart: newPos,
                    selectionEnd: newPos,
                };
            }
        }

        if (key === '[') {
            if (value.slice(selectionStart - 3, selectionStart) === '[[[') {
                const insertText = '[' + selected + '\n]';
                const newValue = replaceRange(value, selectionStart, selectionEnd, insertText);
                return {
                    handled: true,
                    value: newValue,
                    selectionStart: selectionStart + 1,
                    selectionEnd: selectionStart + 1 + selected.length,
                };
            }

            if (value.slice(selectionStart - 2, selectionStart) === '--') {
                const dateStr = dayjs().format('YYYY-MM-DD');
                const dateTimeStr = dayjs().format('YYYY-MM-DDTHH:mm:ss');
                // The date is the page and the time its label; a space would join them into one name.
                const insertText = `[${dateStr}|${dateTimeStr}]`;
                const newValue = replaceRange(value, selectionStart, selectionEnd, insertText);
                return {
                    handled: true,
                    value: newValue,
                    selectionStart: selectionStart + 11,
                    selectionEnd: selectionStart + 11,
                };
            }

            if (value.slice(selectionStart - 2, selectionStart) === '[[') {
                const insertText = '[#!' + selected + '\n]';
                const newValue = replaceRange(value, selectionStart, selectionEnd, insertText);
                return {
                    handled: true,
                    value: newValue,
                    selectionStart: selectionStart + 3,
                    selectionEnd: selectionStart + 3 + selected.length,
                };
            }
        }

        for (const { open, close } of openClose) {
            if (key === open) {
                const insertText = open + selected + close;
                const newValue = replaceRange(value, selectionStart, selectionEnd, insertText);
                return {
                    handled: true,
                    value: newValue,
                    selectionStart: selectionStart + 1,
                    selectionEnd: selectionStart + 1 + selected.length,
                };
            }
        }

        if (key === 'Backspace') {
            if (
                value.slice(selectionStart - 3, selectionStart) === '[[[' &&
                value[selectionEnd] === '\n' &&
                value.slice(selectionEnd + 1, selectionEnd + 4) === ']]]'
            ) {
                let start = selectionStart - 3;
                let end = selectionEnd + 4;
                if (value[selectionStart - 4] === '[' && value[selectionEnd + 4] === ']') {
                    start = selectionStart - 4;
                    end = selectionEnd + 5;
                }

                const inner = value.substring(selectionStart, selectionEnd);
                const insertText = value[selectionStart - 4] === '[' && value[selectionEnd + 4] === ']'
                    ? inner + '\n'
                    : inner;
                const newValue = replaceRange(value, start, end, insertText);
                const newPos = start;
                return {
                    handled: true,
                    value: newValue,
                    selectionStart: newPos,
                    selectionEnd: newPos,
                };
            }

            for (const { open, close } of openClose) {
                if (value[selectionStart - 1] === open && value[selectionEnd] === close) {
                    const newValue = replaceRange(value, selectionStart - 1, selectionEnd + 1, selected);
                    const newPosStart = Math.max(0, selectionStart - 1);
                    const newPosEnd = newPosStart + selected.length;
                    return {
                        handled: true,
                        value: newValue,
                        selectionStart: newPosStart,
                        selectionEnd: newPosEnd,
                    };
                }
            }
        }

        return { handled: false };
    }

    function setTextarea(el, result) {
        el.value = result.value;
        el.selectionStart = result.selectionStart;
        el.selectionEnd = result.selectionEnd;
        $(el).trigger('input');
    }

    function applyToTextareaElement(el, e) {
        const result = applyEditorRule({
            value: el.value,
            selectionStart: el.selectionStart,
            selectionEnd: el.selectionEnd,
            key: e.key,
            shiftKey: !!e.shiftKey,
            isComposing: !!e.isComposing,
        });
        if (!result.handled)
            return;

        e.preventDefault();
        setTextarea(el, result);
    }

    // 이미 다른 핸들러가 처리한 키에는 손대지 않는다. 자동완성처럼 떠 있는 동안 Tab·Enter를
    // 가져가는 UI가 있고, 그때 여기서 한 번 더 편집하면 두 편집이 같은 좌표를 놓고 겹친다.
    // 등록 순서로만 막으면 순서를 바꾸는 순간 조용히 되살아나는 종류의 버그다.
    function alreadyHandled(e) {
        if (!e)
            return false;
        if (typeof e.isDefaultPrevented === 'function' && e.isDefaultPrevented())
            return true;
        return !!e.defaultPrevented;
    }

    function codeMirrorSelection(cm) {
        const doc = cm.getDoc();
        return {
            value: doc.getValue(),
            start: cm.indexFromPos(doc.getCursor('from')),
            end: cm.indexFromPos(doc.getCursor('to')),
        };
    }

    function setCodeMirror(cm, result) {
        const doc = cm.getDoc();
        doc.setValue(result.value);
        doc.setSelection(cm.posFromIndex(result.selectionStart), cm.posFromIndex(result.selectionEnd));
        cm.focus();
    }

    function applyToCodeMirrorInstance(cm, e) {
        const at = codeMirrorSelection(cm);
        const result = applyEditorRule({
            value: at.value,
            selectionStart: at.start,
            selectionEnd: at.end,
            key: e.key,
            shiftKey: !!e.shiftKey,
            isComposing: !!e.isComposing,
        });

        if (!result.handled)
            return;

        e.preventDefault();
        setCodeMirror(cm, result);
    }

    function addEventListener(selector, options) {
        const skipWhen = skipper(options);
        $(selector).each(function () {
            const el = this;
            // 한글 IME는 keydown 전에 선택 범위를 강제 해제하는 경우가 있음.
            // mouseup/keyup 시점에 비선택(collapsed) 상태가 아닐 때만 저장해 두고,
            // keydown에서 IME(key==='Process')로 선택이 사라져 있으면 그것을 쓴다.
            let savedSel = null;

            function updateSavedSel() {
                savedSel = el.selectionStart !== el.selectionEnd
                    ? { start: el.selectionStart, end: el.selectionEnd, value: el.value }
                    : null;
            }

            el.addEventListener('mouseup', updateSavedSel);
            el.addEventListener('keyup',   updateSavedSel);

            // The text and selection at the last keydown that did not say what it would write.
            let unknownKeyAt = null;

            $(el).on('keydown', function (e) {
                unknownKeyAt = null;
                if (skipWhen && skipWhen(e))
                    return;
                if (alreadyHandled(e))
                    return;
                if (keyIsUnknown(e.key)) {
                    const dropped = el.selectionStart === el.selectionEnd && savedSel !== null && savedSel.value === el.value;
                    unknownKeyAt = dropped
                        ? { value: el.value, start: savedSel.start, end: savedSel.end }
                        : { value: el.value, start: el.selectionStart, end: el.selectionEnd };
                    return;
                }
                applyToTextareaElement(el, e);
            });
            el.addEventListener('compositionstart', function () {
                unknownKeyAt = null;
            });
            // A character written straight in is `insertText`; one being composed is
            // `insertCompositionText`, and is never a pair's opening.
            el.addEventListener('input', function (e) {
                const before = unknownKeyAt;
                unknownKeyAt = null;
                if (e.inputType !== 'insertText' || e.isComposing)
                    return;
                const result = closeAfterWrite(before, el.value, e.data || '');
                if (result)
                    setTextarea(el, result);
            });
        });
    }

    // 페이지가 "이 키는 지금 내 것"이라고 말할 수 있게 하는 통로.
    //
    // 자동완성 목록이 떠 있는 동안 Tab·Enter는 목록의 것이지 편집기의 것이 아니다. 등록 순서로
    // 정하면 두 줄의 위치가 곧 동작이 되어, 순서를 바꾸는 사람에게 아무 신호도 남지 않는다.
    // 물어보는 방식이면 누가 먼저 등록됐든 답이 같다.
    function skipper(options) {
        return options && typeof options.skipWhen === 'function' ? options.skipWhen : null;
    }

    function addCodeMirrorEventListener(cm, options) {
        if (!cm || typeof cm.on !== 'function')
            return;
        const skipWhen = skipper(options);
        // The text and selection at the last keydown that did not say what it would write.
        let unknownKeyAt = null;
        cm.on('keydown', function (instance, e) {
            unknownKeyAt = null;
            if (skipWhen && skipWhen(e))
                return;
            if (alreadyHandled(e))
                return;
            if (keyIsUnknown(e.key)) {
                unknownKeyAt = codeMirrorSelection(instance);
                return;
            }
            applyToCodeMirrorInstance(instance, e);
        });
        // CodeMirror says `+input` for a character written straight in, `*compose` for one an
        // input method is composing, and `paste` for a paste. Only the first can open a pair.
        cm.on('inputRead', function (instance, change) {
            const before = unknownKeyAt;
            unknownKeyAt = null;
            if (change.origin !== '+input')
                return;
            const result = closeAfterWrite(before, instance.getDoc().getValue(), change.text.join('\n'));
            if (result)
                setCodeMirror(instance, result);
        });
    }

    if(typeof window.AhaWiki === 'undefined') {
        window.AhaWiki = {};
    }

    window.AhaWiki.Editor = {
        addEventListener,
        addCodeMirrorEventListener,
    };
})();
