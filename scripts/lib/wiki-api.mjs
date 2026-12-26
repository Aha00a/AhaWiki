// How a script asks a wiki, and what one that rewrites pages is started with and ends by saying.
// Seven scripts ask one. Until 2026-12-27 each had the request written out, and the five that
// rewrite pages all the rest of this too: they are one-offs, and each was begun from the one before.

/**
 * A wiki to be asked: `api(method, path, body)` with the bearer key, JSON in and out. It answers
 * `{ok, status, text, json}` whatever the status, `json` null when it is not that -- a save that is
 * refused says why in `text`, and what to make of it is the script's. A `FormData` goes as it is, and
 * fetch writes its multipart content type with the boundary.
 */
export function wikiApi(origin, apiKey, fetchImpl = fetch) {
    return async function api(method, path, body) {
        const isForm = body instanceof FormData;
        const response = await fetchImpl(`${origin}${path}`, {
            method,
            headers: {authorization: `Bearer ${apiKey}`, ...(body && !isForm ? {'content-type': 'application/json'} : {})},
            ...(body ? {body: isForm ? body : JSON.stringify(body)} : {}),
        });
        const text = await response.text();
        let json = null;
        try { json = JSON.parse(text); } catch { /* answered with something that is not JSON */ }
        return {ok: response.ok, status: response.status, text, json};
    };
}

/** The pages of a wiki, to be read by name and saved over the revision that was read. */
export function wikiPages(origin, {apiKey, comment}) {
    const api = wikiApi(origin, apiKey);
    const at = name => `/api/v1/page/${encodeURIComponent(name)}`;
    return {
        api,
        read: name => api('GET', at(name)),
        write: (name, text, revision) => api('POST', at(name), {revision, text, comment, minorEdit: false}),
    };
}

/**
 * What a script that rewrites pages is started with: the key, `--apply`, without which it changes
 * nothing, and `--comment="..."`, which the history of each page it saves will show. `missing` is what
 * it cannot start without, in words, or nothing.
 */
export function rewriteOptions(argv = process.argv, env = process.env) {
    const apiKey = env.AHAWIKI_API_KEY;
    const apply = argv.includes('--apply');
    const comment = (argv.find(a => a.startsWith('--comment=')) || '').slice('--comment='.length);
    return {apiKey, apply, comment, missing: !apiKey ? 'AHAWIKI_API_KEY is not set.' : apply && !comment ? '--apply needs --comment="..."' : ''};
}

/** What came of it, list by list, and the exit status: 1 when something is in the list `failed`. */
export function report(lists, apply) {
    for (const [name, list] of Object.entries(lists)) {
        console.log(`\n${name}: ${list.length}`);
        for (const line of list) console.log(`  ${line}`);
    }
    if (!apply) console.log('\nReport only. Pass --apply --comment="..." to save it.');
    return lists.failed.length ? 1 : 0;
}
