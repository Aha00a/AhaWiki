// Rewrites the hand-written `writer` property in Schema blocks to `author`.
//
// schema.org has no `writer`, and no screenwriter property either, so 137 pages were carrying a
// line that reads like structured data and is not. The converter never produced it -- `Writer`
// was unmapped and passed through capitalised, and was lowercased by hand. The mapping table now
// sends those labels to `author`; this fixes what was already written.
//
//   node scripts/writer-to-author.mjs                          report only, changes nothing
//   node scripts/writer-to-author.mjs --apply --comment="..."  rewrite the clean pages
//
// Needs AHAWIKI_API_KEY. Never write a key into this repository.
//
// A page that already has its own `author` line is reported and skipped: `author` may hold the
// novelist while `writer` holds the screenwriter, and merging them would claim they are the same
// person. Those are for a human to decide.

import { startedDirectly } from './lib/started-directly.mjs';
import { report, rewriteOptions, wikiPages } from './lib/wiki-api.mjs';

// The pages to visit: a tsv of "site<TAB>page", from CalculatedSchemaOrg where prop = 'writer'.
const PageList = process.env.WRITER_PAGES_FILE;

const options = rewriteOptions();

// Only a line that starts a field with the bare property name; a "# Writer" comment is left alone.
const isWriter = line => line.startsWith('writer\t');
const isAuthor = line => line.startsWith('author\t');

// A page holds several Schema blocks -- 구르미 그린 달빛 types the novel as Book and the drama as
// TVSeries -- so the two properties clash only inside one block. Checking the whole page called
// both of those a conflict when the author was the novelist and the writer the screenwriter.
export function planFor(content) {
    const lines = content.split('\n');
    const blockOf = [];
    // The counter only ever goes up. Resetting it when a block closes gave the next block the
    // same id as the first, so two properties in different blocks looked like one clash.
    let opened = 0;
    let inside = false;
    for (const line of lines) {
        if (/^\[\[\[#!\s*Schema\b/i.test(line)) { opened += 1; inside = true; }
        else if (line.startsWith(']]]')) inside = false;
        blockOf.push(inside ? opened : null);
    }

    const writers = lines.map((l, i) => isWriter(l) ? i : -1).filter(i => i >= 0);
    if (!writers.length) return {kind: 'no-writer-line'};

    const authorBlocks = new Set(lines.map((l, i) => isAuthor(l) ? blockOf[i] : null).filter(b => b !== null));
    const clashing = writers.filter(i => authorBlocks.has(blockOf[i]));
    if (clashing.length) return {kind: 'conflict', hits: clashing.length};

    const next = lines.map((l, i) => writers.includes(i) ? 'author\t' + l.slice('writer\t'.length) : l);
    return {kind: 'rewrite', hits: writers.length, next: next.join('\n')};
}

async function main() {
    if (options.missing) { console.error(options.missing); return 1; }
    if (!PageList) { console.error('WRITER_PAGES_FILE is not set (tsv of "site<TAB>page").'); return 1; }

    const fs = await import('node:fs');
    const siteHost = {'1': 'aha00a.com', '6': 'fuerinha.ahawiki.net'};
    const rows = fs.readFileSync(PageList, 'utf8').trim().split('\n')
        .map(l => l.split('\t'))
        .map(([site, page]) => ({host: siteHost[site.trim()], page: page.trim()}))
        .filter(r => r.host && r.page);

    const buckets = {rewrite: [], conflict: [], 'no-writer-line': [], failed: []};

    for (const {host, page} of rows) {
        const {read, write} = wikiPages(`https://${host}`, options);
        const current = await read(page);
        if (!current.ok || !current.json) { buckets.failed.push(`${host} ${page}: read ${current.status}`); continue; }

        const plan = planFor(current.json.content);
        if (plan.kind !== 'rewrite') { buckets[plan.kind].push(`${host} ${page}`); continue; }

        if (!options.apply) { buckets.rewrite.push(`${host} ${page} (${plan.hits} line(s))`); continue; }

        const saved = await write(page, plan.next, current.json.revision);
        if (saved.ok) buckets.rewrite.push(`OK   ${host} ${page} r${current.json.revision} -> r${current.json.revision + 1}`);
        else buckets.failed.push(`${host} ${page}: save ${saved.status} ${saved.text.slice(0, 120)}`);
    }

    return report(buckets, options.apply);
}

// Importing this file must not start rewriting pages -- the test below only wants planFor.
if (startedDirectly(import.meta.url)) process.exit(await main());
