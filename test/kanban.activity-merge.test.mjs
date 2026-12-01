// A card's Activity is merged as a union of entries (mergeComments) wherever this board and the
// server's meet: a replay of the changes not saved yet (rebaseKanbanColumns -- the first save of a
// visit, a 409 retry) and a remote update (mergeRemoteKanbanColumns), which merges the card open in
// the modal by a call of its own. Every case below runs through all three. Why the merge is what it
// is: wiki page Dev Kanban Realtime, «댓글 병합이 중요한 이유».
import test from 'node:test';
import assert from 'node:assert/strict';
import { activityLine, loadKanbanHooks } from './lib/kanban-board.mjs';

const { rebaseKanbanColumns, mergeRemoteKanbanColumns } = loadKanbanHooks().hooks;

// Results come from the sandbox realm, whose prototypes strict deepEqual rejects; JSON brings them
// back as plain host objects. Inputs are copied too, because a merge writes into this board's cards.
const plain = value => JSON.parse(JSON.stringify(value));
const board = comments => [{ title: 'L1', lineNumber: 0, cards: [{ id: 'a', text: 'A', classNames: [], lineNumber: 0, description: [], comments, properties: {} }] }];
const merges = {
    'replay': (base, local, server) => rebaseKanbanColumns(base, local, server, ''),
    'remote update': (base, local, server) => mergeRemoteKanbanColumns(base, local, server, ''),
    'remote update, card open': (base, local, server) => mergeRemoteKanbanColumns(base, local, server, 'a'),
};
// Defines the test once for each merge. `merged` takes the card's Activity as base, here and on the
// server, and gives back what the merge kept, each entry as one line.
const eachMerge = (name, check) => {
    for (const [how, merge] of Object.entries(merges)) {
        test(`${name} -- ${how}`, () => check((base, local, server) => plain(merge(plain(board(base)), plain(board(local)), plain(board(server))).columns)[0].cards[0].comments.map(activityLine)));
    }
};

eachMerge('entries both sides added at the end are all kept, the server’s first', merged => {
    const entry = header => ({ header, details: [] });
    assert.deepEqual(merged([entry('h1')], [entry('h1'), entry('here')], [entry('h1'), entry('there')]), ['h1', 'there', 'here']);
});

// Two files dropped on a card in one second write two entries under one header, because the header
// is the author and the time to the second (buildCommentEntry). Until 2026-12-01 the merge told
// entries apart by header alone, within each side as well as across them, so it kept the first of
// the two, and the save after it wrote the page without the second.
const atTen = '[User:Alice] [2026-12-01]T10:00:00Z';
const upload = file => ({ header: atTen, details: [`[[Attachment(${file})]]`] });

eachMerge('entries under one header all survive', merged => {
    const dropped = [upload('one.png'), upload('two.png')];
    assert.deepEqual(merged(dropped, dropped, dropped), dropped.map(activityLine));
});

eachMerge('entries both sides added under one header are all kept, the server’s first', merged => {
    // One author's two tabs, each dropping a file in the same second.
    assert.deepEqual(merged([], [upload('here.png')], [upload('there.png')]), [upload('there.png'), upload('here.png')].map(activityLine));
});

eachMerge('an entry written twice stays twice, and a third written here is added', merged => {
    // A property set to a value, to another and back within one second writes the same entry twice.
    // The merge counts entries: it keeps as many of each as the side that has more.
    const same = { header: atTen, details: ['Card Property Update - x'] };
    assert.deepEqual(merged([same, same], [same, same], [same, same]), [same, same].map(activityLine));
    assert.deepEqual(merged([same, same], [same, same, same], [same, same]), [same, same, same].map(activityLine));
});

eachMerge('an entry read back from the page is the entry this tab wrote, though the page trims it', merged => {
    // The board reads each line of an entry trimmed (parseKanbanText); this tab holds its entries as
    // they were written. Were they compared as they are, padding written here would make the entry two.
    const written = { header: atTen, details: [' padded '] };
    const readBack = { header: atTen, details: ['padded'] };
    assert.deepEqual(merged([written], [written], [readBack]), [activityLine(readBack)]);
});

// The board writes a new entry at the top. Until 2026-12-01 the merge put an entry only this side
// had after all of the server's, so every save that went through a replay -- the first of a visit,
// a 409 retry -- moved the entry it added to the bottom.
const old = { header: '[User:Bob] [2026-11-30]T09:00:00Z', details: ['old'] };
const mine = { header: atTen, details: ['mine'] };
const theirs = { header: '[User:Carol] [2026-12-01]T10:00:00Z', details: ['theirs'] };

eachMerge('an entry added here stays at the top, where the board wrote it', merged => {
    assert.deepEqual(merged([old], [mine, old], [old]), [mine, old].map(activityLine));
});

eachMerge('where both sides added entries at the top, the server’s come first, then this side’s', merged => {
    assert.deepEqual(merged([old], [mine, old], [theirs, old]), [theirs, mine, old].map(activityLine));
});
