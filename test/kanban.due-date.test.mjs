// A card's due date is coloured when it has passed (due-date-overdue) or falls today or tomorrow
// (due-date-soon), except in the last list, which is where finished cards go. The stylesheet had
// both colours from 2026-05-23, and nothing gave a card either class until 2026-12-02.
import test from 'node:test';
import assert from 'node:assert/strict';
import { bootBoard, fakeKanbanServer as fakeServer, loadKanbanHooks, setColumnRects, settle } from './lib/kanban-board.mjs';

const { hooks } = loadKanbanHooks();

test('a date before today is overdue, today and tomorrow are soon, and a later one is neither', () => {
    const now = new Date(2026, 11, 2, 15, 30);
    assert.equal(hooks.getDueDateClass('2026-12-01', now), 'due-date-overdue');
    assert.equal(hooks.getDueDateClass('2025-12-31', now), 'due-date-overdue');
    assert.equal(hooks.getDueDateClass('2026-12-02', now), 'due-date-soon');
    assert.equal(hooks.getDueDateClass('2026-12-03', now), 'due-date-soon');
    assert.equal(hooks.getDueDateClass('2026-12-04', now), '');
});

test('tomorrow crosses the end of a year and a leap day, by the calendar and not by 24 hours', () => {
    const lastMinuteOfTheYear = new Date(2026, 11, 31, 23, 59);
    assert.equal(hooks.getDueDateClass('2027-01-01', lastMinuteOfTheYear), 'due-date-soon');
    assert.equal(hooks.getDueDateClass('2027-01-02', lastMinuteOfTheYear), '');
    assert.equal(hooks.getDueDateClass('2028-02-29', new Date(2028, 1, 28)), 'due-date-soon');
    assert.equal(hooks.getDueDateClass('2028-03-01', new Date(2028, 1, 28)), '');
    assert.equal(hooks.getDueDateClass('2028-03-01', new Date(2028, 1, 29)), 'due-date-soon');
    assert.equal(hooks.getDueDateClass('2028-02-28', new Date(2028, 1, 29)), 'due-date-overdue');
});

test('anything but the form the date picker writes is left as it was written', () => {
    const now = new Date(2026, 11, 2);
    ['', '11/30 <tentative>', '2026-1-5', '2026-12-01 morning', 'yesterday'].forEach((text) => {
        assert.equal(hooks.getDueDateClass(text, now), '', text);
    });
});

// Its own and not the board's: a check that worked out tomorrow with the code it checks would agree with it when both were wrong.
const ymd = (date) => [date.getFullYear(), String(date.getMonth() + 1).padStart(2, '0'), String(date.getDate()).padStart(2, '0')].join('-');
// Tomorrow by this file's clock is today or tomorrow by the board's, even if midnight falls between.
const now = new Date();
const tomorrow = ymd(new Date(now.getFullYear(), now.getMonth(), now.getDate() + 1));

const card = (id, dueDate) => [`==== ${id} ==== #${id}`, '===== Property', ` * DueDate: [${dueDate}]`, '===== Activity'];
const dueDateOf = (root, id) => root.querySelectorAll('.kanban-card')
    .find((element) => element.getAttribute('data-card-id') === id)
    .querySelector('.kanban-card-due-date');
const colourOf = (root, id) => ['due-date-overdue', 'due-date-soon']
    .filter((name) => dueDateOf(root, id).classList.contains(name)).join(' ');

test('a board colours the due dates in every list but the last', () => {
    const { root } = bootBoard({ writable: true, content: [
        '=== To do', ...card('past', '2000-01-01'), ...card('tomorrow', tomorrow), ...card('later', '2999-12-31'), ...card('tentative', '11/30 <tentative>'),
        '=== Doing', ...card('past-doing', '2000-01-01'),
        '=== Done', ...card('past-done', '2000-01-01'), ...card('tomorrow-done', tomorrow),
    ].join('\n') });

    assert.equal(colourOf(root, 'past'), 'due-date-overdue');
    assert.equal(colourOf(root, 'tomorrow'), 'due-date-soon');
    assert.equal(colourOf(root, 'later'), '');
    assert.equal(colourOf(root, 'tentative'), '');
    assert.equal(colourOf(root, 'past-doing'), 'due-date-overdue');
    assert.equal(colourOf(root, 'past-done'), '');
    assert.equal(colourOf(root, 'tomorrow-done'), '');
    // Shown as the card's other counts are, coloured or not.
    assert.ok(dueDateOf(root, 'tentative').classList.contains('kanban-card-stat'));
});

test('a board of one list has no list of finished cards, so its dates are coloured, read-only too', () => {
    const { root } = bootBoard({ writable: false, content: ['=== Errands', ...card('past', '2000-01-01')].join('\n') });
    assert.equal(colourOf(root, 'past'), 'due-date-overdue');
});

test('a card dragged into the last list is drawn again without its colour', async () => {
    const lines = [
        '=== To do', ...card('late', '2000-01-01'),
        '=== Doing', ...card('busy', '2999-12-31'),
        '=== Done', ...card('finished', '2000-01-01'),
    ];
    const server = fakeServer({ text: ['[[[#!Kanban', ...lines, ']]]'].join('\n'), revision: 1 });
    const ui = bootBoard({ writable: true, content: lines.join('\n'), revision: 1, fetchImpl: server.fetch, wrap: { lineStart: 1, lineEnd: lines.length + 2 } });
    assert.equal(colourOf(ui.root, 'late'), 'due-date-overdue');

    const columns = ui.board.querySelectorAll('.kanban-column');
    const lists = ui.board.querySelectorAll('.kanban-card-list');
    setColumnRects(columns);
    const dragged = lists[0].querySelectorAll('.kanban-card')[0];
    lists[2].appendChild(dragged);
    ui.sortableCreates.find((entry) => entry.element === lists[0]).options.onEnd({
        item: dragged, from: lists[0], to: lists[2], oldIndex: 1, newIndex: 2,
        originalEvent: { clientX: 2 * 120 + 50, clientY: 100 },
    });
    await settle();

    assert.equal(colourOf(ui.root, 'late'), '');
    assert.equal(server.posts.length, 1);
    const saved = server.text.split('\n');
    assert.ok(saved.indexOf('=== Done') < saved.indexOf('==== late ==== #late'), server.text);
});
