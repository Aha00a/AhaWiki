/**
 * Text typed in the editor and not saved: asked about once when the page is left, and offered again
 * when the same text is next opened for editing in this tab. Until 2026-12-27 a reload or a click on
 * a link took it without a word.
 *
 *  - It is kept in sessionStorage, which outlives a reload and goes with the tab, so the text of a
 *    page only its owner may read does not stay behind on the computer.
 *  - It is offered, never put in by itself. Whoever left it on purpose would find the text they had
 *    given up in the editor again, and save it along with their next change.
 *  - It is kept with the text it was typed over. When the page holds another one by now, the offer
 *    says so: saving what is put back would take that change out again, and the server, which is told
 *    the revision that is open, would not refuse it.
 *  - A section opened by its Edit link is known by its lines and by its text, since its lines move
 *    when something is saved above it. The drafts of a page's other sections stay where they are.
 *
 * Wiki page Dev Editor, «저장하지 않은 글».
 */
(function (root) {
    const pauseMs = 300;

    /**
     * Watches the edit form. `getText` and `setText` read and replace what is in the editor, `say`
     * gives a word in the reader's language, and `onNote` is called when the offer has come or gone,
     * which moves what is under it.
     *
     * Returns `saved`, to be called once the server has taken the text.
     */
    function watch({ form, pageName, getText, setText, say, onNote }) {
        const storageKey = 'ahawiki-edit-draft:' + pageName;
        const textarea = form.querySelector('textarea[name=text]');
        const hiddenValue = (name) => (form.querySelector(`input[type=hidden][name=${name}]`) || { value: '' }).value;
        const lines = `${hiddenValue('lineStart')}-${hiddenValue('lineEnd')}`;
        const revision = hiddenValue('revision');
        // What the server sent, not what is in the box: Firefox puts typed text back on a reload.
        const opened = textarea.defaultValue.replace(/\r\n?/g, '\n');

        const isHere = (draft) => draft.lines === lines || draft.over === opened;
        let offered = read().filter((draft) => isHere(draft) && draft.text !== opened);
        let safeText = opened;
        let isAsking = false;
        let timer = null;
        const note = document.createElement('div');

        function read() {
            try {
                return JSON.parse(root.sessionStorage.getItem(storageKey)) || [];
            } catch (e) {
                return [];
            }
        }

        function store() {
            clearTimeout(timer);
            const elsewhere = read().filter((draft) => !isHere(draft));
            const drafts = elsewhere.concat(offered, getText() === safeText ? [] : [typed()]);
            try {
                if (drafts.length) root.sessionStorage.setItem(storageKey, JSON.stringify(drafts));
                else root.sessionStorage.removeItem(storageKey);
            } catch (e) {
                // No storage, or no room in it. Leaving is still asked about.
            }
        }

        // What else the form has for a person to fill in: the comment, the minor edit, and who may
        // read the page -- put back without that one, a page meant for one reader is saved for all.
        const otherFields = () => [...form.elements].filter((field) => field.name && field.type !== 'hidden' && field !== textarea);
        const answerOf = (field) => field.type === 'checkbox' ? 'checked' : 'value';

        function typed() {
            return {
                time: Date.now(),
                revision,
                lines,
                over: opened,
                text: getText(),
                fields: Object.fromEntries(otherFields().map((field) => [field.name, field[answerOf(field)]])),
            };
        }

        function ask(e) {
            store();
            e.preventDefault();
            e.returnValue = true; // Chrome before 119 asks for this one.
        }

        // The question is there only while there is something to lose: a page that listens for
        // `beforeunload` is not kept by Firefox for the Back button.
        function update() {
            if ((getText() !== safeText) !== isAsking) {
                isAsking = !isAsking;
                root[isAsking ? 'addEventListener' : 'removeEventListener']('beforeunload', ask);
            }
            clearTimeout(timer);
            timer = setTimeout(store, pauseMs);
        }

        // The last one typed is offered first. There is more than one only when an offer was left
        // unanswered and something else was typed.
        function offer() {
            const draft = offered[offered.length - 1];
            note.remove();
            if (draft) {
                const time = new Date(draft.time).toLocaleString([], { dateStyle: 'medium', timeStyle: 'short' });
                note.className = 'flashMessage warning editDraft';
                note.setAttribute('role', 'status');
                note.replaceChildren(element('span', say('draft.found').replace('{time}', time)));
                if (draft.over !== opened && draft.revision !== revision) {
                    const changes = element('a', say('draft.changes'));
                    changes.href = `?action=diff&before=${draft.revision}&after=${revision}`;
                    changes.target = '_blank';
                    changes.rel = 'noopener nofollow';
                    note.append(element('span', say('draft.changed')), changes);
                }
                note.append(button('draft.restore', true), button('draft.discard', false));
                form.before(note);
            }
            onNote();
        }

        function element(name, text) {
            const made = document.createElement(name);
            made.textContent = text;
            return made;
        }

        function button(key, isWanted) {
            const made = element('button', say(key));
            made.type = 'button';
            made.addEventListener('click', function () {
                const draft = offered.pop();
                if (isWanted) {
                    otherFields().filter((field) => field.name in draft.fields).forEach(function (field) {
                        field[answerOf(field)] = draft.fields[field.name];
                    });
                    setText(draft.text);
                }
                update();
                offer();
            });
            return made;
        }

        // jQuery's, because the editor tells of a change with `$textarea.trigger('input')`, which a
        // listener of the browser's own does not hear.
        root.jQuery(form).on('input change', update);
        if (offered.length) {
            if (getText() !== opened) setText(opened);
            offer();
        }
        update();

        return {
            saved() {
                offered = [];
                safeText = getText();
                update();
                store();
            },
        };
    }

    root.AhaWiki = root.AhaWiki || {};
    root.AhaWiki.EditDraft = { watch };
})(window);
