// What deleting a Kanban card, or one of its attachments, deletes with it.
//
// Until 2026-12-01 deleting a card deleted every file its Attachment property named, before the
// card's removal was saved, and the confirm named only the card. The property is page text: anyone
// who may edit the page can list another card's files in a card, or every file of the page, and
// whoever deleted that card as spam deleted them all for good. Two cards naming one file lost it
// together the same way. Taking one attachment off a card did the same to the file.
//
// Now the card, or the attachment, is saved away first, and then only the files nothing else
// names are deleted; the confirm lists them. The server refuses a file the page still names
// (WikiAttachment.deleteAttachment, WikiAttachmentDeleteSpec), and the board says which it kept.
// Wiki page InterpreterKanban, «카드와 첨부를 지울 때».
import test from 'node:test';
import assert from 'node:assert/strict';
import { bootBoard, fakeKanbanServer, settle } from './lib/kanban-board.mjs';

const a = 'a.png/a.2026-12-01T10-00-00.png';
const b = 'b.pdf/b.2026-12-01T10-00-01.pdf';
const storedA = 'a.2026-12-01T10-00-00.png';
const storedB = 'b.2026-12-01T10-00-01.pdf';
const macro = key => `[[Attachment(${key})]]`;
// What a drop on a card writes: the file in the card's Attachment property, and an Activity entry
// holding only the file. Each at its own second: entries that share a header are merged into one
// when a save is replayed onto the page, which is another matter than what is tested here.
const uploadRecord = (key, second) => [` * [User:Bob] [2026-12-01]T10:00:${second}Z`, `  * ${macro(key)}`];

// The board on a page with a line before it and one after it. Drawn, its opener is line 2.
const page = (lines, after = 'after the board') => ['= Title', '[[[#!Kanban', ...lines, ']]]', after].join('\n');
function open(lines, { hash, confirm, after, ...server } = {}) {
    const fake = fakeKanbanServer({ text: page(lines, after), revision: 5, ...server });
    const ui = bootBoard({
        writable: true, content: lines.join('\n'), revision: 5, fetchImpl: fake.fetch,
        wrap: { lineStart: 2, lineEnd: lines.length + 3 }, hash, confirm,
    });
    return { server: fake, ui };
}
const deleteCard = ui => ui.body.querySelector('.kanban-modal-btn-delete').dispatchEvent({ type: 'click' });
// The trash button beside one value of a card's Attachment property, in the card's dialog.
const removeAttachment = (ui, value) => ui.body.querySelectorAll('.kanban-attachment-remove-btn')
    .find(button => button.parentElement.children[0].textContent === value)
    .dispatchEvent({ type: 'click' });

// A card listing a file another card shows, and one of its own -- written with a width, which is
// not part of the file's key.
const spamAndKeeper = [
    '=== ToDo',
    '==== Spam ==== #spam',
    '===== Property',
    ' * Attachment',
    `  * ${macro(a)}`,
    `  * ${macro(b + ', 300px')}`,
    '===== Activity',
    '==== Keeper ==== #keeper',
    '===== Property',
    ` * Attachment: ${macro(a)}`,
    '===== Activity',
    ...uploadRecord(a, '01'),
];

test('deleting a card deletes only the files no other card names, once the card is saved away', async () => {
    const { server, ui } = open(spamAndKeeper, { hash: '#spam' });
    deleteCard(ui);
    await settle();

    assert.deepEqual(server.deletes.map(request => request.objectKey), [b], 'the file the other card shows is not asked for');
    assert.ok(!server.deletes[0].pageText.includes('#spam'), 'the card was saved away before its file was deleted');
    assert.ok(server.text.includes('#keeper') && server.text.includes(macro(a)) && !server.text.includes('#spam'), server.text);
});

test('the confirm lists the files the card takes with it, and only those', () => {
    const { ui } = open(spamAndKeeper, { hash: '#spam', confirm: () => false });
    deleteCard(ui);

    assert.equal(ui.confirms.length, 1);
    const [asked] = ui.confirms;
    assert.ok(asked.includes('Delete card "Spam"?'), asked);
    assert.ok(asked.includes(storedB), 'the file to be deleted is named: ' + asked);
    assert.ok(!asked.includes(storedA), 'the file another card shows is not named as deleted: ' + asked);
    assert.match(asked, /1 file it names is kept, because another card names it too/, 'and the one kept is counted');
});

test('a card whose removal is not saved keeps its files', async () => {
    const { server, ui } = open(spamAndKeeper, { hash: '#spam', beforeSave: () => { throw new Error('the network is down'); } });
    deleteCard(ui);
    await settle();

    assert.equal(server.posts.length, 1, 'the save was tried');
    assert.deepEqual(server.deletes, [], 'and nothing was deleted');
});

test('the files the server keeps because the page still names them are reported', async () => {
    const { server, ui } = open(spamAndKeeper, {
        hash: '#spam',
        // The page shows the file outside the board too, which the board does not see.
        after: macro(b),
        refuseDelete: (params, state) => state.text.includes(params.objectKey.split('/').pop()),
    });
    deleteCard(ui);
    await settle();

    assert.deepEqual(server.deletes.map(request => request.objectKey), [b]);
    const toast = ui.body.querySelector('.kanban-conflict-toast-message');
    assert.ok(toast && toast.textContent.includes(storedB), 'the kept file is named: ' + (toast && toast.textContent));
});

// Two cards naming one file, each with what a drop wrote.
const sharing = [
    '=== ToDo',
    '==== X ==== #x',
    '===== Property',
    ' * Attachment',
    `  * ${macro(a)}`,
    `  * ${macro(b)}`,
    '===== Activity',
    ...uploadRecord(b, '02'),
    ...uploadRecord(a, '01'),
    '==== Y ==== #y',
    '===== Property',
    ` * Attachment: ${macro(a)}`,
    '===== Activity',
];

// The lines of one section of one card, `===== Property` say, in a page's text.
const sectionOf = (text, cardId, name) => {
    const lines = text.split('\n');
    const start = lines.indexOf(`===== ${name}`, lines.findIndex(line => line.endsWith(` #${cardId}`)));
    const end = lines.findIndex((line, index) => index > start && /^=/.test(line));
    return lines.slice(start + 1, end).join('\n');
};

test('an attachment another card names is taken off the card, and its file is kept', async () => {
    const { server, ui } = open(sharing, { hash: '#x' });
    removeAttachment(ui, macro(a));
    await settle();

    assert.match(ui.confirms[0], /다른 곳.*파일은 지우지 않습니다/, ui.confirms[0]);
    assert.deepEqual(server.deletes, [], 'no file was asked for');
    assert.equal(sectionOf(server.text, 'x', 'Property'), ` * Attachment: ${macro(b)}`, 'card X lists only its other file');
    assert.equal(sectionOf(server.text, 'y', 'Property'), ` * Attachment: ${macro(a)}`, 'card Y still has it');
});

test('an attachment nothing else names is deleted once it is saved off the card', async () => {
    const { server, ui } = open(sharing, { hash: '#x' });
    removeAttachment(ui, macro(b));
    await settle();

    assert.equal(ui.confirms[0], '이 첨부파일을 삭제할까요?');
    assert.deepEqual(server.deletes.map(request => [request.objectKey, request.evenIfNamed]), [[b, 'true']],
        'asked for with evenIfNamed: the card\'s Activity still holds the record of its upload');
    assert.ok(!sectionOf(server.deletes[0].pageText, 'x', 'Property').includes(storedB), 'it was saved off the card first');
    const activity = sectionOf(server.text, 'x', 'Activity');
    assert.ok(activity.includes(macro(b)) && activity.includes(macro(a)), 'and the records of the uploads stay, as they did: ' + activity);
});

test('an attachment the page shows outside the board is taken off the card, and its file is kept', async () => {
    const { server, ui } = open(sharing, { hash: '#x', after: `A diagram: ${macro(b)}` });
    removeAttachment(ui, macro(b));
    await settle();

    assert.deepEqual(server.deletes, [], 'no file was asked for');
    assert.ok(!sectionOf(server.text, 'x', 'Property').includes(storedB), 'though it is off the card');
    const toast = ui.body.querySelector('.kanban-conflict-toast-message');
    assert.ok(toast && toast.textContent.includes(storedB), 'and the board says it was kept: ' + (toast && toast.textContent));
});
