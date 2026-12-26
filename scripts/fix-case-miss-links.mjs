// Repairs a link that misses an existing page by case: `[PHP]` where the page is `Php`.
//
// Page.name is utf8mb4_bin, so the two are different names and always will be. The link renders
// as an invitation to write a page that is already written, and nothing about it looks wrong --
// it is spelled the way the reader expects the product to be spelled. That is why these sat
// unnoticed: PHP, ASP.NET and ffmpeg are the correct names of the things. The pages are just
// called something else.
//
//   node scripts/fix-case-miss-links.mjs                          report only, changes nothing
//   node scripts/fix-case-miss-links.mjs --apply --comment="..."  rewrite
//   node scripts/fix-case-miss-links.mjs --apply --comment="..." --only="Waveform"
//
// Needs AHAWIKI_API_KEY. Never write a key into this repository.
//
// It writes `[Php|PHP]`, not `[Php]`: the link goes to the page that exists and the reader still
// sees what the author wrote. One of these pages is a CV, where "Asp.Net" for ASP.NET would be a
// change to how someone presents themselves, not a repair. The pipe form is exactly for this.
//
// It rewrites by offset rather than by replacing the text, because a page also *documents* this
// markup, and `[PHP]` inside a [[[block]]] or backticks must not be touched. The masking below is
// the renderer's order, with regions blanked to the same length so offsets stay true.

import { regexLink, maskUnlinkable } from './lib/ahamark.mjs';
import { startedDirectly } from './lib/started-directly.mjs';
import { report, rewriteOptions, wikiPages } from './lib/wiki-api.mjs';

const options = rewriteOptions();
// Repeat --only to name pages. The first run of any rewrite should be one page, read back.
const only = process.argv.filter(a => a.startsWith('--only=')).map(a => a.slice('--only='.length));

// Found by scripts/audit.wiki.mjs's near-miss pass. Each was checked by reading the target page:
// Php, Asp and Asp.Net are typed ComputerLanguage, FFmpeg describes the tool.
const Repairs = [
    {host: 'aha00a.com', page: 'Aha00aResume'},
    {host: 'aha00a.com', page: 'Computer Language'},
    {host: 'aha00a.com', page: 'Waveform'},
    {host: 'aha00a.com', page: '끄적끄적201201'},
];

/** The written spelling, and the page it was meant to reach. */
const RealPage = new Map([
    ['PHP', 'Php'],
    ['ASP', 'Asp'],
    ['ASP.NET', 'Asp.Net'],
    ['ffmpeg', 'FFmpeg'],
]);

// Re-exported so the test can reach it by the name it checks; the definition lives with the
// link pattern it has to agree with.
export { maskUnlinkable };

export function planFor(content) {
    const masked = maskUnlinkable(content);
    const edits = [];

    for (const m of masked.matchAll(regexLink)) {
        if (m[1] || m[2]) continue;                              // escaped, or a bare URL
        // Only the bare `[Target]` alternative. A link that already carries an alias says what
        // its author meant, and `[Target Alias]` -- one page name since 2026-09-14 -- is a
        // different repair.
        if (m[6] === undefined) continue;
        const written = m[6].startsWith('wiki:') ? m[6].slice(5) : m[6];
        const real = RealPage.get(written);
        if (!real || real === written) continue;
        edits.push({start: m.index, end: m.index + m[0].length, from: m[0], to: `[${real}|${written}]`});
    }

    if (!edits.length) return {kind: 'nothing-to-do'};
    let next = content;
    for (const e of [...edits].reverse()) next = next.slice(0, e.start) + e.to + next.slice(e.end);
    return {kind: 'rewrite', edits, next};
}

async function main() {
    if (options.missing) { console.error(options.missing); return 1; }

    const failed = [];
    let changed = 0;

    for (const {host, page} of Repairs) {
        if (only.length && !only.includes(page)) continue;
        const {read, write} = wikiPages(`https://${host}`, options);
        const current = await read(page);
        if (!current.ok || !current.json) { failed.push(`${host} ${page}: read ${current.status}`); continue; }

        const plan = planFor(current.json.content);
        if (plan.kind !== 'rewrite') { console.log(`\n${host} ${page}: nothing to do`); continue; }

        console.log(`\n${host} ${page}: ${plan.edits.length} link(s)`);
        for (const e of plan.edits) {
            const line = current.json.content.slice(0, e.start).split('\n').length;
            console.log(`  line ${line}: ${e.from}  ->  ${e.to}`);
        }
        changed += plan.edits.length;

        if (!options.apply) continue;
        const saved = await write(page, plan.next, current.json.revision);
        if (saved.ok) console.log(`  saved r${current.json.revision} -> r${current.json.revision + 1}`);
        else failed.push(`${host} ${page}: save ${saved.status} ${saved.text.slice(0, 120)}`);
    }

    console.log(`\n${changed} link(s) ${options.apply ? 'rewritten' : 'to rewrite'}`);
    return report({failed}, options.apply);
}

// Importing this file must not start rewriting pages -- the test only wants planFor.
if (startedDirectly(import.meta.url)) process.exit(await main());
