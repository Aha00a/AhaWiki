// The MCP server that lets an agent use the wiki. The protocol half is tested apart from the
// wiki half: the first is a function from a message to its answer, the second is the tools over a
// fake of the wiki's API. What is asserted is what an agent would trip on -- a write tool it was
// never meant to have, a save with no revision, a failure that kills the call instead of being
// read by the model. The reasons are on the wiki page Dev Mcp.
import test from 'node:test';
import assert from 'node:assert/strict';
import { createServer } from '../scripts/lib/mcp.mjs';
import { readReport, renameReport, wikiTools, wikiCaller } from '../scripts/mcp.ahawiki.mjs';

function serverWith({ write = false, answers = {} } = {}) {
    const calls = [];
    const call = async (method, path, body) => {
        calls.push({ method, path, body });
        const key = `${method} ${path.split('?')[0]}`;
        if (!(key in answers)) throw new Error(`404 no such route in the fake: ${key}`);
        const answer = answers[key];
        return typeof answer === 'function' ? answer(path, body) : answer;
    };
    const server = createServer({ name: 'ahawiki', version: '0', tools: wikiTools({ call, write }) });
    const rpc = (method, params, id = 1) => server.handle({ jsonrpc: '2.0', id, method, params });
    return { rpc, calls, server };
}

test('initialize answers with its name, its tools capability and a protocol version', async () => {
    const { rpc } = serverWith();
    const { result } = await rpc('initialize', { protocolVersion: '2024-11-05' });
    assert.equal(result.serverInfo.name, 'ahawiki');
    assert.deepEqual(result.capabilities, { tools: {} });
    assert.match(result.protocolVersion, /^\d{4}-\d{2}-\d{2}$/);
});

test('a notification gets no answer, and an unknown request gets a method-not-found error', async () => {
    const { server } = serverWith();
    assert.equal(await server.handle({ jsonrpc: '2.0', method: 'notifications/initialized' }), null);
    const answer = await server.handle({ jsonrpc: '2.0', id: 7, method: 'resources/list' });
    assert.equal(answer.id, 7);
    assert.equal(answer.error.code, -32601);
});

test('without the write switch the agent is not offered a way to change a page', async () => {
    const names = async write => (await serverWith({ write }).rpc('tools/list')).result.tools.map(t => t.name);
    for (const tool of ['ahawiki_save_page', 'ahawiki_rename_page', 'ahawiki_delete_page', 'ahawiki_upload_attachment']) {
        assert.ok(!(await names(false)).includes(tool), tool);
        assert.ok((await names(true)).includes(tool), tool);
    }
    assert.ok((await names(false)).includes('ahawiki_search'), 'the read tools are there either way');
});

test('every tool says what it is for and what it takes', async () => {
    for (const tool of (await serverWith({ write: true }).rpc('tools/list')).result.tools) {
        assert.ok(tool.description.length > 30, `${tool.name} needs a description a model can choose by`);
        assert.equal(tool.inputSchema.type, 'object');
    }
});

test('search asks the API for the query, encoded, and shows each hit with its words', async () => {
    const { rpc, calls } = serverWith({
        answers: { 'GET /api/v1/search': { q: '날짜 & 속성', truncated: false, pages: [{ name: 'Alpha', dateTime: '2026-10-24T10:00:00', snippet: '…the hit…' }] } },
    });
    const { result } = await rpc('tools/call', { name: 'ahawiki_search', arguments: { q: '날짜 & 속성', limit: 5 } });
    assert.equal(calls[0].path, `/api/v1/search?q=${encodeURIComponent('날짜 & 속성')}&limit=5`);
    assert.match(result.content[0].text, /- Alpha \(2026-10-24T10:00:00\)\n  …the hit…/);
});

test('search says so when nothing matches, and when the limit cut the list', async () => {
    const empty = serverWith({ answers: { 'GET /api/v1/search': { q: 'zzz', truncated: false, pages: [] } } });
    assert.match((await empty.rpc('tools/call', { name: 'ahawiki_search', arguments: { q: 'zzz' } })).result.content[0].text, /No page matches "zzz"/);
    const cut = serverWith({ answers: { 'GET /api/v1/search': { q: 'a', truncated: true, pages: [{ name: 'A', dateTime: 'x', snippet: 's' }] } } });
    assert.match((await cut.rpc('tools/call', { name: 'ahawiki_search', arguments: { q: 'a' } })).result.content[0].text, /more pages match/);
});

test('query hands the block text to the API, encoded, and lists each page with its values and what the limit left out', async () => {
    const text = 'Movie\nwhere\tcountryOfOrigin\t=\tKR\nshow\tratingValue\nlimit\t1';
    const { rpc, calls } = serverWith({
        answers: { 'GET /api/v1/query': { total: 2, show: ['ratingValue'], pages: [{ name: '기생충', values: { countryOfOrigin: ['KR'], ratingValue: ['9.0'] } }] } },
    });
    const { result } = await rpc('tools/call', { name: 'ahawiki_query', arguments: { query: text } });
    assert.equal(calls[0].path, `/api/v1/query?q=${encodeURIComponent(text)}`);
    assert.equal(result.content[0].text, '- 기생충 -- countryOfOrigin: KR; ratingValue: 9.0\n(2 pages match; 1 shown -- raise limit for more)');
    const none = serverWith({ answers: { 'GET /api/v1/query': { total: 0, show: [], pages: [] } } });
    assert.equal((await none.rpc('tools/call', { name: 'ahawiki_query', arguments: { query: 'Movie' } })).result.content[0].text, 'No page matches.');
    assert.ok(!(await serverWith().rpc('tools/list')).result.tools.every(t => t.name !== 'ahawiki_query'), 'a read tool, there without the write switch');
});

test('reading a page reports the revision a later save needs, and encodes the name', async () => {
    const { rpc, calls } = serverWith({ answers: { 'GET /api/v1/page/Dev%20Less%2FA': { revision: 12, content: '= Less' } } });
    const { result } = await rpc('tools/call', { name: 'ahawiki_read_page', arguments: { name: 'Dev Less/A' } });
    assert.equal(calls[0].path, '/api/v1/page/Dev%20Less%2FA');
    assert.equal(result.content[0].text, 'revision: 12\n\n= Less');
});

// Since 2027-01-02 an old revision can be read, and a page's revisions listed.
test('reading an old revision asks for it, and says that it is one and which is the latest', async () => {
    const old = { revision: 3, latestRevision: 7, dateTime: '2026-12-28T23:10:00', comment: 'rows taken out', content: '= Table' };
    const { rpc, calls } = serverWith({ answers: { 'GET /api/v1/page/Places': old } });
    const { result } = await rpc('tools/call', { name: 'ahawiki_read_page', arguments: { name: 'Places', revision: 3 } });
    assert.equal(calls[0].path, '/api/v1/page/Places?revision=3');
    assert.equal(result.content[0].text, 'revision: 3 (an old revision, saved 2026-12-28T23:10:00: rows taken out; the latest is 7, and a save needs that one)\n\n= Table');

    // The latest asked for by its number is the latest: nothing to warn of.
    assert.equal(readReport({ revision: 7, latestRevision: 7, dateTime: '2026-12-30T01:00:00', comment: '', content: '= Table' }), 'revision: 7\n\n= Table');
    // No number of a revision is asked of the API at all.
    for (const revision of [0, -1, 1.5, '3']) {
        const answer = await rpc('tools/call', { name: 'ahawiki_read_page', arguments: { name: 'Places', revision } });
        assert.ok(answer.result.isError, String(revision));
    }
    assert.equal(calls.length, 1);
});

test('the history of a page asks for its revisions, and lists them with when, by whom and why', async () => {
    const history = { name: 'Places', latestRevision: 7, revisions: [
        { revision: 7, dateTime: '2026-12-30T01:00:00', nickname: 'owner', comment: 'two rows', isMinorEdit: false },
        { revision: 6, dateTime: '2026-12-29T22:00:00', nickname: null, comment: '', isMinorEdit: true },
    ] };
    const { rpc, calls } = serverWith({ answers: { 'GET /api/v1/revisions/Places': history, 'GET /api/v1/revisions/A%2FB%20%26%20more': { ...history, revisions: [] } } });
    const { result } = await rpc('tools/call', { name: 'ahawiki_page_history', arguments: { name: 'Places' } });
    assert.equal(calls[0].path, '/api/v1/revisions/Places?limit=50');
    assert.equal(result.content[0].text, 'latest revision: 7\n- r7 2026-12-30T01:00:00 owner — two rows\n- r6 2026-12-29T22:00:00 (minor)');

    // The name is encoded as a page's is, and the ones before a revision are asked for by its number.
    const before = await rpc('tools/call', { name: 'ahawiki_page_history', arguments: { name: 'A/B & more', limit: 5, beforeRevision: 6 } });
    assert.equal(calls[1].path, '/api/v1/revisions/A%2FB%20%26%20more?limit=5&beforeRevision=6');
    assert.equal(before.result.content[0].text, 'latest revision: 7');

    // A name that is no page is the API's 404, which the tool hands on as an error.
    const none = await rpc('tools/call', { name: 'ahawiki_page_history', arguments: { name: 'Gone' } });
    assert.ok(none.result.isError);
});

test('backlinks encodes the name and says so when nothing links to it', async () => {
    const { rpc, calls } = serverWith({ answers: { 'GET /api/v1/backlinks/ToDo%20A%2FB': { name: 'ToDo A/B', backlinks: [{ name: 'Kanban' }, { name: 'Log' }] } } });
    const { result } = await rpc('tools/call', { name: 'ahawiki_backlinks', arguments: { name: 'ToDo A/B' } });
    assert.equal(calls[0].path, '/api/v1/backlinks/ToDo%20A%2FB');
    assert.equal(result.content[0].text, '- Kanban\n- Log');
    const none = serverWith({ answers: { 'GET /api/v1/backlinks/Lone': { name: 'Lone', backlinks: [] } } });
    assert.equal((await none.rpc('tools/call', { name: 'ahawiki_backlinks', arguments: { name: 'Lone' } })).result.content[0].text, 'No page links to "Lone".');
});

test('a save sends the revision it was given, and is minor unless told otherwise', async () => {
    const { rpc, calls } = serverWith({ write: true, answers: { 'POST /api/v1/page/Notes': { name: 'Notes', revision: 5 } } });
    const { result } = await rpc('tools/call', { name: 'ahawiki_save_page', arguments: { name: 'Notes', text: 'new', revision: 4, comment: 'why' } });
    assert.deepEqual(calls[0].body, { revision: 4, text: 'new', comment: 'why', minorEdit: true });
    assert.equal(result.content[0].text, 'Saved Notes as revision 5.');
});

test('a save with no revision, or no comment, is refused before it reaches the wiki', async () => {
    const { rpc, calls } = serverWith({ write: true, answers: { 'POST /api/v1/page/Notes': { name: 'Notes', revision: 5 } } });
    const noRevision = (await rpc('tools/call', { name: 'ahawiki_save_page', arguments: { name: 'Notes', text: 't', comment: 'c' } })).result;
    assert.equal(noRevision.isError, true);
    assert.match(noRevision.content[0].text, /revision is required/);
    const noComment = (await rpc('tools/call', { name: 'ahawiki_save_page', arguments: { name: 'Notes', text: 't', revision: 1, comment: '  ' } })).result;
    assert.equal(noComment.isError, true);
    assert.equal(calls.length, 0, 'nothing was sent');
});

test('a delete sends the revision it read and the confirmation, and needs a revision first', async () => {
    const { rpc, calls } = serverWith({ write: true, answers: { 'DELETE /api/v1/page/ToDo%20A': { ok: true, name: 'ToDo A', deletedRevision: 7 } } });
    const noRevision = (await rpc('tools/call', { name: 'ahawiki_delete_page', arguments: { name: 'ToDo A' } })).result;
    assert.equal(noRevision.isError, true);
    assert.equal(calls.length, 0, 'nothing was sent without a revision');
    const { result } = await rpc('tools/call', { name: 'ahawiki_delete_page', arguments: { name: 'ToDo A', revision: 7 } });
    assert.deepEqual(calls[0], { method: 'DELETE', path: '/api/v1/page/ToDo%20A', body: { revision: 7, confirm: true } });
    assert.match(result.content[0].text, /Deleted ToDo A at revision 7/);
});

test('a rename sends the revision and a comment, and refuses without either', async () => {
    const { rpc, calls } = serverWith({ write: true, answers: { 'POST /api/v1/rename': { name: 'Old', newName: 'New', revision: 3 } } });
    for (const args of [{ name: 'Old', newName: 'New', comment: 'c' }, { name: 'Old', newName: 'New', revision: 3, comment: ' ' }, { name: 'Old', newName: ' ', revision: 3, comment: 'c' }]) {
        assert.equal((await rpc('tools/call', { name: 'ahawiki_rename_page', arguments: args })).result.isError, true);
    }
    assert.equal(calls.length, 0, 'nothing was sent');
    const { result } = await rpc('tools/call', { name: 'ahawiki_rename_page', arguments: { name: 'Old', newName: 'New', revision: 3, comment: 'clearer name' } });
    assert.deepEqual(calls[0].body, { name: 'Old', newName: 'New', revision: 3, comment: 'clearer name' });
    assert.match(result.content[0].text, /Renamed Old to New/);
});

// Since 2026-12-30 a rename may write the links to the page, on the pages that have them, to the new name.
test('a rename asked to rewrite the links says so, and reports which pages it rewrote and whether a redirect was left', async () => {
    const whole = { name: 'Old', newName: 'New', revision: 3, redirect: false, rewritten: [{ name: '2019-12-28', revision: 5, links: 2, values: 0 }, { name: 'Branch', revision: 2, links: 1, values: 1 }], left: [], leftUnnamed: 0 };
    const { rpc, calls } = serverWith({ write: true, answers: { 'POST /api/v1/rename': whole } });
    const { result } = await rpc('tools/call', { name: 'ahawiki_rename_page', arguments: { name: 'Old', newName: 'New', revision: 3, comment: 'moved', rewriteLinks: true } });
    assert.deepEqual(calls[0].body, { name: 'Old', newName: 'New', revision: 3, comment: 'moved', rewriteLinks: true });
    assert.equal(result.content[0].text, 'Renamed Old to New. Rewrote 2019-12-28 (2 links, now revision 5), Branch (1 link, 1 value, now revision 2). Nothing names Old any more, and no redirect was left there.');

    // A row of a #!Map named as the page is written too (since 2027-01-02), and said apart from a link.
    assert.equal(
        renameReport({ ...whole, rewritten: [{ name: 'Places', revision: 4, links: 0, values: 0, rows: 1 }] }),
        'Renamed Old to New. Rewrote Places (1 map row, now revision 4). Nothing names Old any more, and no redirect was left there.',
    );

    // A link that stays keeps the redirect, and the report says where it is: a page the caller may not read by its number.
    assert.equal(
        renameReport({ ...whole, redirect: true, rewritten: [], left: ['Branch'], leftUnnamed: 2 }),
        'Renamed Old to New. No page had a link or a value to rewrite. The old name is still named on Branch, 2 you may not read, so Old redirects to the new name.',
    );
    // Without the option the answer has none of this, and the report is the one there always was.
    assert.equal(renameReport({ name: 'Old', newName: 'New', revision: 3 }), 'Renamed Old to New; Old now redirects there.');

    // Who may read the page (since 2027-01-02): the rules written for it moved with it, said last,
    // and a page that left a rule for names like its old one is anyone's, said first.
    assert.equal(
        renameReport({ name: 'Old', newName: 'New', revision: 3, permissionRules: 2 }),
        'Renamed Old to New; Old now redirects there. The 2 rules of who may read and change it, written for its own name, moved with it.',
    );
    // And its attachments, files and rows (the same evening): without them its pictures were gone.
    assert.equal(
        renameReport({ name: 'Old', newName: 'New', revision: 3, permissionRules: 2, attachments: 1 }),
        'Renamed Old to New; Old now redirects there. The 2 rules of who may read and change it, written for its own name, moved with it. Its 1 attachment moved with it.',
    );
    assert.equal(renameReport({ name: 'Old', newName: 'New', revision: 3, attachments: 12 }), 'Renamed Old to New; Old now redirects there. Its 12 attachments moved with it.');
    assert.equal(
        renameReport({ ...whole, rewritten: [], openedToAnyone: true }),
        'WARNING: anyone can read New now, and could not read Old: the rule that kept it from them is for names like the old one. Renamed Old to New. No page had a link or a value to rewrite. Nothing names Old any more, and no redirect was left there.',
    );
});

test('an upload posts the file as multipart, typed by its extension, and hands back the line to put in the page', async () => {
    const calls = [];
    const call = async (method, path, body) => {
        calls.push({ method, path, body });
        return { objectKey: 'k', attachmentMacro: '[[Attachment(shot.png/shot.2026-11-26T19-00-00.png)]]', fileUrl: 'u', contentType: 'image/png' };
    };
    const read = async file => { assert.equal(file, 'C:/tmp/shot.png'); return Buffer.from([1, 2, 3]); };
    const server = createServer({ name: 'ahawiki', version: '0', tools: wikiTools({ call, write: true, read }) });
    const answer = await server.handle({ jsonrpc: '2.0', id: 1, method: 'tools/call', params: { name: 'ahawiki_upload_attachment', arguments: { name: '회의 기록', file: 'C:/tmp/shot.png' } } });
    assert.equal(calls[0].method, 'POST');
    assert.equal(calls[0].path, '/api/v1/attachment/%ED%9A%8C%EC%9D%98%20%EA%B8%B0%EB%A1%9D');
    assert.ok(calls[0].body instanceof FormData);
    const part = calls[0].body.get('file');
    assert.equal(part.name, 'shot.png');
    assert.equal(part.type, 'image/png');
    assert.deepEqual([...new Uint8Array(await part.arrayBuffer())], [1, 2, 3]);
    assert.match(answer.result.content[0].text, /\[\[Attachment\(shot\.png\/shot\.2026-11-26T19-00-00\.png\)\]\]$/);
});

test('an upload without a file path is refused before anything is read or sent', async () => {
    const { rpc, calls } = serverWith({ write: true });
    const { result } = await rpc('tools/call', { name: 'ahawiki_upload_attachment', arguments: { name: 'Notes', file: ' ' } });
    assert.equal(result.isError, true);
    assert.equal(calls.length, 0);
});

test('the caller sends a FormData body as it is, leaving the multipart content type to fetch', async () => {
    const seen = [];
    const fetchImpl = async (url, init) => { seen.push(init); return { ok: true, status: 200, text: async () => '{"ok":true}' }; };
    const call = wikiCaller({ baseUrl: 'https://wiki.example', apiKey: 'k', fetchImpl });
    const form = new FormData();
    await call('POST', '/api/v1/attachment/X', form);
    assert.equal(seen[0].body, form);
    assert.equal(seen[0].headers['content-type'], undefined);
    assert.equal(seen[0].headers.authorization, 'Bearer k');
});

test('a failure in a tool comes back for the model to read, not as a protocol error', async () => {
    const { rpc } = serverWith({ answers: { 'GET /api/v1/page/Gone': () => { throw new Error('404 Page not found.'); } } });
    const answer = await rpc('tools/call', { name: 'ahawiki_read_page', arguments: { name: 'Gone' } });
    assert.equal(answer.error, undefined);
    assert.equal(answer.result.isError, true);
    assert.match(answer.result.content[0].text, /404 Page not found/);
});

test('calling a tool that does not exist is a protocol error', async () => {
    const answer = await serverWith().rpc('tools/call', { name: 'ahawiki_delete_everything', arguments: {} });
    assert.equal(answer.error.code, -32602);
});

test('the caller sends the key as a bearer token and turns a non-2xx into an error naming the status', async () => {
    const seen = [];
    const fetchImpl = async (url, init) => {
        seen.push({ url, init });
        return { ok: false, status: 409, text: async () => JSON.stringify({ error: 'revision conflict' }) };
    };
    const call = wikiCaller({ baseUrl: 'https://wiki.example', apiKey: 'k', fetchImpl });
    await assert.rejects(call('POST', '/api/v1/page/X', { revision: 1 }), /409 revision conflict/);
    assert.equal(seen[0].url, 'https://wiki.example/api/v1/page/X');
    assert.equal(seen[0].init.headers.authorization, 'Bearer k');
    assert.equal(seen[0].init.headers['content-type'], 'application/json');
});

// The list tool's description is what an agent picks a tool by. It said «newest first» until
// 2026-11-21, while /api/v1/pages answers in name order, so an agent asked what changed lately
// could answer from the alphabetically first fifty and never look at recent_changes.
test('list_pages says it lists by name, keeps the order it is given, and points at recent_changes for recency', async () => {
    const { rpc } = serverWith({ answers: { 'GET /api/v1/pages': { pages: [
        { name: 'Alpha', revision: 3, size: 10, dateTime: '2026-11-01T00:00:00' },
        { name: 'Beta', revision: 1, size: 20, dateTime: '2026-11-20T00:00:00' },
    ] } } });
    const { result: listed } = await rpc('tools/list', {});
    const tool = listed.tools.find((t) => t.name === 'ahawiki_list_pages');
    assert.match(tool.description, /name order/);
    assert.doesNotMatch(tool.description, /newest/);
    assert.match(tool.description, /ahawiki_recent_changes/);
    const { result } = await rpc('tools/call', { name: 'ahawiki_list_pages', arguments: { prefix: '' } });
    const text = result.content[0].text;
    assert.ok(text.indexOf('Alpha') < text.indexOf('Beta'), text);
});
