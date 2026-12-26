// Fills [[RecentChanges]]: asks GET /api/change for the wiki's last edits and writes them, newest
// first, the edits of one page that follow each other by one person in one row.
//
// app/views/macros/RecentChanges.scala.html writes the form, the empty table and the tag that
// loads this file, so only a page with the list does; a page with two lists loads it twice, and
// the second time finds nothing left to fill. The list is a table where there is room for its
// columns beside one another, and a few lines for each edit where there is not
// (interpreter.less) -- what a cell holds is what it is called by there, `changedPage` and the rest.
//
// An inline script of the page until 2026-12-27, which nothing could run without a server;
// test/manual/recent-changes/ runs this one.
(function () {
    'use strict';

    const escapeHtml = (text) => window.AhaWiki.DomUtil.escapeHtml(text);
    const pageUrl = (name) => '/w/' + window.AhaWiki.PageNameUrl.encode(name);

    // The edits as they came, newest first, with those of one row together.
    function inRows(edits) {
        const rows = [];
        const what = (edit) => JSON.stringify([edit.name, edit.nickname || '', edit.remoteAddressMasked || '']);
        for (const edit of edits) {
            const row = rows[rows.length - 1];
            if (row && what(row[0]) === what(edit)) row.push(edit);
            else rows.push([edit]);
        }
        return rows;
    }

    // Faded when it is true of some of the row's edits and not of all.
    function mark(symbol, label, row, isSo) {
        const count = row.filter(isSo).length;
        if (!count) return '';
        const isPartial = count < row.length;
        const words = escapeHtml(isPartial ? `${label} (some grouped revisions)` : label);
        return `<span class="revisionFlagIcon${isPartial ? ' is-partial' : ''}" title="${words}" aria-label="${words}">${symbol}</span>`;
    }

    function author(edit) {
        if (!edit.nickname) return escapeHtml(edit.remoteAddressMasked);
        const name = escapeHtml(edit.nickname);
        const picture = edit.profileImageUrl ? `<img src="${escapeHtml(edit.profileImageUrl)}" alt="${name}" class="userInlineProfileImage"/>` : '';
        return `<span class="userInlineProfile">${picture}<a href="${escapeHtml(pageUrl('User:' + edit.nickname))}">${name}</a></span>`;
    }

    // A date and its time stay on one line; the day is written once for a row of one day.
    function times(newest, oldest) {
        const whole = (text) => `<span class="changedAt">${escapeHtml(text.slice(0, -3))}<span class="changedSecond">${escapeHtml(text.slice(-3))}</span></span>`;
        if (newest === oldest) return whole(newest.dateTime);
        const isSameDay = newest.dateTime.slice(0, 10) === oldest.dateTime.slice(0, 10);
        return `${whole(oldest.dateTime)} ~ ${whole(isSameDay ? newest.dateTime.slice(11) : newest.dateTime)}`;
    }

    // `commentInlineHtml` is markup the server has drawn; everything else here is text.
    function comment(edit) {
        const how = (edit.isMinorEdit ? '[minor] ' : '') + (edit.viaApi ? `[viaApi${edit.userApiKeyName ? ':' + edit.userApiKeyName : ''}] ` : '');
        return (how ? `<span class="changedHow">${escapeHtml(how)}</span>` : '') + (edit.commentInlineHtml || escapeHtml(edit.comment));
    }

    // Each under its revision's number, unless there is one alone: the row has said its number then.
    function comments(row, digits) {
        if (row.length === 1) return comment(row[0]);
        return `<ol style="--digits: ${digits}">${row.map((edit) => `<li value="${Number(edit.revision)}">${comment(edit)}</li>`).join('')}</ol>`;
    }

    function rowHtml(row) {
        const newest = row[0], oldest = row[row.length - 1];
        const revisions = row.map((edit) => Number(edit.revision));
        const first = Math.min(...revisions), last = Math.max(...revisions);
        const keys = [...new Set(row.map((edit) => edit.userApiKeyName).filter(Boolean))];
        // From before the first of them, so that what the first one changed is in it: until
        // 2026-12-27 a row of 348~350 led to what 349 and 350 had changed.
        const diffUrl = `${pageUrl(newest.name)}?action=diff${first === last ? '' : `&before=${first - 1}`}&after=${last}`;
        return '<tr>'
            + `<td class="changedPage"><a href="${escapeHtml(pageUrl(newest.name))}">${escapeHtml(newest.name)}</a></td>`
            + `<td class="changedRevision"><a rel="nofollow" href="${escapeHtml(diffUrl)}">${first === last ? last : `${first}~${last}`}</a></td>`
            + `<td class="changedWhen">${times(newest, oldest)}</td>`
            + `<td class="changedBy" title="${escapeHtml(newest.remoteAddressMasked)}">${author(newest)}</td>`
            + `<td class="changedFrom">${escapeHtml(newest.remoteAddressMasked)}</td>`
            + `<td class="changedWhat">${comments(row, String(last).length)}</td>`
            + `<td class="revisionFlagColumn">${mark('✏️', 'Minor edit', row, (edit) => edit.isMinorEdit)}</td>`
            + `<td class="revisionFlagColumn">${mark('🔌', ['Via API', ...keys].join(': '), row, (edit) => edit.viaApi)}</td>`
            + '</tr>';
    }

    function fill(macro) {
        const form = macro.querySelector('.macro-recent-changes-form');
        const status = macro.querySelector('.macro-recent-changes-status');
        const table = macro.querySelector('.macro-recent-changes-table');

        // Two asked for one after the other can be answered the other way around: the last one asked
        // for is the one shown.
        let turns = 0;
        async function load() {
            const turn = ++turns;
            status.textContent = 'Loading recent changes...';
            status.classList.add('is-loading');
            status.style.display = '';
            table.style.display = 'none';
            const asked = new URLSearchParams({
                name: macro.dataset.pageName,
                includeMinorEdit: form.includeMinorEdit.checked ? 1 : 0,
                includeViaApi: form.includeViaApi.checked ? 1 : 0,
                limit: form.limit.value || 100,
            });
            try {
                const answer = await fetch('/api/change?' + asked, { credentials: 'same-origin' });
                if (!answer.ok) throw new Error(`HTTP ${answer.status}`);
                const edits = await answer.json();
                if (turn !== turns) return;
                table.querySelector('tbody').innerHTML = inRows(edits).map(rowHtml).join('');
                status.style.display = 'none';
                table.style.display = '';
            } catch (e) {
                if (turn !== turns) return;
                status.textContent = 'Failed to load recent changes. ' + e;
                status.classList.remove('is-loading');
            }
        }

        form.addEventListener('submit', (event) => {
            event.preventDefault();
            load();
        });
        form.includeMinorEdit.addEventListener('change', load);
        form.includeViaApi.addEventListener('change', load);
        load();
    }

    document.querySelectorAll('.macroRecentChanges:not([data-filled])').forEach((macro) => {
        macro.dataset.filled = 'true';
        if (macro.querySelector('.macro-recent-changes-form')) fill(macro);
    });
})();
