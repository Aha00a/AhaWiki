// How the scripts ask a wiki (scripts/lib/wiki-api.mjs), over a made-up fetch: what a save sends, what
// comes back when the answer is not JSON, and that one which rewrites pages does not start without a key
// and does not save without a comment. A run that only reports reads real pages and shows none of these.
import test from 'node:test';
import assert from 'node:assert/strict';
import { report, rewriteOptions, wikiApi, wikiPages } from '../scripts/lib/wiki-api.mjs';

function fakeFetch(answer) {
    const asked = [];
    const fetchImpl = async (url, options) => {
        asked.push({ url, ...options });
        return { ok: answer.status < 300, status: answer.status, text: async () => answer.text };
    };
    return { asked, fetchImpl };
}

test('a question carries the key and no body, and an answer that is not JSON is its text', async () => {
    const { asked, fetchImpl } = fakeFetch({ status: 502, text: '<html>Bad Gateway</html>' });
    const answer = await wikiApi('https://wiki.example', 'k', fetchImpl)('GET', '/api/v1/pages');
    assert.deepEqual(asked, [{ url: 'https://wiki.example/api/v1/pages', method: 'GET', headers: { authorization: 'Bearer k' } }]);
    assert.deepEqual(answer, { ok: false, status: 502, text: '<html>Bad Gateway</html>', json: null });
});

test('a body goes as JSON, and a form as it is, for fetch to name its boundary', async () => {
    const { asked, fetchImpl } = fakeFetch({ status: 200, text: '{"revision":4}' });
    const api = wikiApi('https://wiki.example', 'k', fetchImpl);
    assert.deepEqual((await api('POST', '/x', { revision: 3 })).json, { revision: 4 });
    const form = new FormData();
    await api('POST', '/y', form);
    assert.equal(asked[0].body, '{"revision":3}');
    assert.equal(asked[0].headers['content-type'], 'application/json');
    assert.equal(asked[1].body, form);
    assert.equal('content-type' in asked[1].headers, false);
});

test('a page is read by its whole name and saved over the revision that was read, with the comment', async (t) => {
    const { asked, fetchImpl } = fakeFetch({ status: 200, text: '{}' });
    t.mock.method(globalThis, 'fetch', fetchImpl);
    const { read, write } = wikiPages('https://wiki.example', { apiKey: 'k', comment: 'why' });
    await read('C# / F#');
    await write('C# / F#', 'text', 7);
    assert.deepEqual(asked.map(a => a.method + ' ' + a.url), ['GET https://wiki.example/api/v1/page/C%23%20%2F%20F%23', 'POST https://wiki.example/api/v1/page/C%23%20%2F%20F%23']);
    assert.deepEqual(JSON.parse(asked[1].body), { revision: 7, text: 'text', comment: 'why', minorEdit: false });
});

test('a script that rewrites pages needs a key, and to save them a comment', () => {
    const key = { AHAWIKI_API_KEY: 'k' };
    assert.match(rewriteOptions(['node', 'x.mjs'], {}).missing, /AHAWIKI_API_KEY/);
    assert.deepEqual(rewriteOptions(['node', 'x.mjs'], key), { apiKey: 'k', apply: false, comment: '', missing: '' });
    assert.match(rewriteOptions(['node', 'x.mjs', '--apply'], key).missing, /--comment/);
    assert.match(rewriteOptions(['node', 'x.mjs', '--apply', '--comment='], key).missing, /--comment/);
    assert.deepEqual(rewriteOptions(['node', 'x.mjs', '--apply', '--comment=a=b'], key), { apiKey: 'k', apply: true, comment: 'a=b', missing: '' });
});

test('the report lists what came of it, and its status is 1 when something failed', (t) => {
    const log = t.mock.method(console, 'log', () => {});
    assert.equal(report({ saved: ['a'], failed: [] }, true), 0);
    assert.deepEqual(log.mock.calls.map(c => c.arguments[0]), ['\nsaved: 1', '  a', '\nfailed: 0']);
    assert.equal(report({ failed: ['b HTTP 409'] }, false), 1);
    assert.match(log.mock.calls.at(-1).arguments[0], /Report only/);
});
