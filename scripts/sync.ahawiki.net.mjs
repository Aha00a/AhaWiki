// Compares the committed page copies under docs/ahawiki.net/ against the live wiki, and
// uploads the ones where only the local side moved. This is the procedure AGENTS.md describes
// under "AhaWikiDoc Sync"; it lived only as prose, so every sync re-implemented it by hand and
// the sweep at the end — the part that catches a page stranded by an earlier missed sync — was
// the part most often skipped.
//
//   node scripts/sync.ahawiki.net.mjs                          report only, changes nothing
//   node scripts/sync.ahawiki.net.mjs --apply --comment="..."  upload the local-ahead pages
//   node scripts/sync.ahawiki.net.mjs --apply --comment="..." --only="Dev Testing"
//   node scripts/sync.ahawiki.net.mjs --apply --comment="..." --create="MacroNew"
//
// Needs AHAWIKI_API_KEY. Never write a key into this repository.
//
// The exported functions are what `test/ahawiki.sync.test.mjs` covers; the CLI below only runs
// when this file is the entry point.
import { createHash } from 'node:crypto';
import { execFileSync } from 'node:child_process';
import { pathToFileURL } from 'node:url';
import { baseUrl, docsGitPath, fileNameCollisions, manifestFileName, rootDir, safeFileName } from './lib/ahawiki.net.mjs';

// How far back to look for the remote content among a file's older committed versions. Deep
// enough to recognise a page last synced many commits ago, bounded so a drifted page cannot
// walk the whole history.
export const historyDepth = 40;

function git(args) {
  return execFileSync('git', args, { cwd: rootDir, encoding: 'utf8', maxBuffer: 64 * 1024 * 1024 });
}

function sha256(text) {
  return createHash('sha256').update(text, 'utf8').digest('hex');
}

/**
 * Whether local file content and a remote contentHash are the same page.
 *
 * The wiki stores a trailing newline the local file does not have, so the raw hashes differ on
 * every page. The remote content itself is not in the page list — only its hash — so this
 * offers the plausible spellings rather than normalising both sides.
 */
export function hashMatches(localContent, remoteContentHash) {
  const remote = String(remoteContentHash ?? '').replace(/^sha256:/, '');
  if (remote === '') return false;
  const withoutTrailing = localContent.replace(/\n+$/, '');
  return [localContent, `${localContent}\n`, withoutTrailing, `${withoutTrailing}\n`]
    .some((candidate) => sha256(candidate) === remote);
}

/**
 * The committed content of every page copy, keyed by filename.
 *
 * Committed rather than working-tree: this tree is normalised to LF, but a file checked out
 * before that attribute existed keeps CRLF in the working copy, and hashing that reports drift
 * on a page nobody touched. It also keeps an unreviewed local edit from being uploaded.
 */
export function readCommittedPages() {
  // -z because git otherwise quotes a Korean filename in octal, unless core.quotePath is off. It
  // is off on the machine that wrote the first such page and on by default in CI.
  const files = git(['ls-tree', '-r', '-z', 'HEAD', '--name-only', docsGitPath])
    .split('\0')
    .filter(Boolean)
    .filter((file) => file !== `${docsGitPath}/${manifestFileName}`);

  return new Map(files.map((file) => [
    file.slice(docsGitPath.length + 1),
    git(['show', `HEAD:${file}`]),
  ]));
}

/**
 * Whether the remote holds some older committed version of this file.
 *
 * If it does, the local side is simply ahead and saving it loses nothing. If it holds content
 * that was never committed here, someone edited the page in the browser and the two sides have
 * to be merged by hand — AGENTS.md is explicit that neither side gets overwritten blindly.
 */
export function remoteIsOlderLocalVersion(file, remoteContentHash) {
  return committedVersions(`${docsGitPath}/${file}`).some(({ commit, path }) => {
    try {
      return hashMatches(git(['show', `${commit}:${path}`]), remoteContentHash);
    } catch {
      return false; // The file did not exist at that commit.
    }
  });
}

/**
 * The commits that touched a file, each with the path the file had in that commit.
 *
 * Followed across renames. Without --follow a renamed page's history starts at the rename, and
 * the wiki, renamed through /api/v1/rename, still holds the content committed under the old
 * name — so the sync called it diverged although nothing had been edited in the browser. That
 * happened to AiAgent on 2026-11-15. The path has to come back with each commit because
 * `git show <commit>:<path>` needs the name the file had then.
 */
export function committedVersions(path) {
  // quotePath off so a Korean name comes back as itself rather than in octal escapes.
  const lines = git(['-c', 'core.quotePath=false', 'log', '--follow', `--max-count=${historyDepth}`,
    '--format=%H', '--name-only', '--', path]).split('\n').map((line) => line.trim());
  const versions = [];
  for (const line of lines) {
    if (/^[0-9a-f]{40}$/.test(line)) versions.push({ commit: line, path: null });
    else if (line !== '' && versions.length > 0 && versions.at(-1).path === null) versions.at(-1).path = line;
  }
  return versions.filter((version) => version.path !== null);
}

/** Sorts every page into one of the six states a sync can find it in. */
export function classify(remotePages, localPages) {
  const inSync = [];
  const localAhead = [];
  const diverged = [];
  const remoteOnly = [];
  const unmirrorable = [];
  const claimed = new Set();

  // Names that are one file here. The wiki can hold `TODO NewUserFlow` and `ToDo NewUserFlow`
  // at once because Page.name is utf8mb4_bin; this filesystem cannot hold both files. One of a
  // group can still be mirrored -- whichever the file actually holds -- and only the rest are
  // stranded. Reported on their own rather than as diverged or wiki-only, because both of those
  // read as "run the download", and the download is exactly what loses one of the pair.
  const byName = new Map(remotePages.map((page) => [page.name, page]));
  const stranded = new Set();
  for (const group of fileNameCollisions(remotePages.map((page) => page.name))) {
    // The map is keyed by the committed file name, which is one particular spelling; the group
    // holds every spelling. Look the file up the way the filesystem would, not the way a Map does.
    const folded = safeFileName(group[0]).toLowerCase();
    const key = [...localPages.keys()].find((name) => name.toLowerCase() === folded);
    const local = key === undefined ? undefined : localPages.get(key);
    const mirrored = local === undefined
      ? undefined
      : group.find((name) => hashMatches(local, byName.get(name)?.contentHash));
    for (const name of group) if (name !== mirrored) stranded.add(name);
  }

  for (const page of remotePages) {
    const file = safeFileName(page.name);
    const local = localPages.get(file);

    if (stranded.has(page.name)) {
      unmirrorable.push(page.name);
      claimed.add(file);
      continue;
    }

    if (local === undefined) {
      remoteOnly.push(page.name);
      continue;
    }

    claimed.add(file);
    const entry = { name: page.name, file, revision: page.revision };

    if (hashMatches(local, page.contentHash)) {
      inSync.push(entry);
    } else if (remoteIsOlderLocalVersion(file, page.contentHash)) {
      localAhead.push(entry);
    } else {
      diverged.push(entry);
    }
  }

  const localOnly = [...localPages.keys()].filter((file) => !claimed.has(file));
  return { inSync, localAhead, diverged, localOnly, remoteOnly, unmirrorable };
}

/**
 * Which of the requested new pages can be created, and which cannot.
 *
 * A page is created only by name. "local only" means no page on the wiki has this name, which is
 * also what a page the owner deleted in the browser looks like, and uploading every local-only
 * file would bring those back with a new revision 1.
 */
export function selectCreations(localOnly, requested) {
  const known = new Set(localOnly);
  return {
    creatable: requested.filter((name) => known.has(name)),
    refused: requested.filter((name) => !known.has(name)),
  };
}

function argValue(argv, flag) {
  const found = argv.find((arg) => arg.startsWith(`${flag}=`));
  return found ? found.slice(flag.length + 1) : null;
}

function argValues(argv, flag) {
  const found = argv.filter((arg) => arg.startsWith(`${flag}=`)).map((arg) => arg.slice(flag.length + 1));
  return found.length > 0 ? found : null;
}

/**
 * Whether the saves are minor edits: true for `--minor`, false for `--major`, null for neither or
 * both. `minorEdit` answers "may the recent-changes list fold this away"; `viaApi` already says a
 * tool uploaded it.
 *
 * There is no default, since 2026-12-22 (owner's decision). From 2026-09-25 the saves were minor
 * unless `--major` was given, on the owner's instruction of 2026-09-19 that a mirror catching up is
 * the tool keeping itself in step; before that, major unless `--minor`. Either default was wrong
 * the time it was forgotten: on 2026-12-22 two owner decisions went up as minor edits because
 * `--major` was left off, and a revision's flag cannot be changed after it is saved.
 */
export function editIsMinor(argv) {
  const minor = argv.includes('--minor');
  const major = argv.includes('--major');
  return minor === major ? null : minor;
}

async function main(argv) {
  const apiKey = process.env.AHAWIKI_API_KEY;
  const apply = argv.includes('--apply');
  const minorEdit = editIsMinor(argv);
  const only = argValues(argv, '--only');
  const create = argValues(argv, '--create') ?? [];
  const comment = argValue(argv, '--comment');

  if (!apiKey) {
    console.error('AHAWIKI_API_KEY is not set.');
    return 1;
  }

  if (apply && !comment) {
    console.error('--apply needs --comment="..." summarizing the actual content change.');
    return 1;
  }

  if (apply && minorEdit === null) {
    console.error('--apply needs --minor or --major, exactly one: --minor when the upload only keeps the'
      + ' wiki in step with a change made for something else, --major when what it says is new to a reader.');
    return 1;
  }

  async function api(method, path, body) {
    const response = await fetch(`${baseUrl}${path}`, {
      method,
      headers: {
        authorization: `Bearer ${apiKey}`,
        ...(body ? { 'content-type': 'application/json' } : {}),
      },
      ...(body ? { body: JSON.stringify(body) } : {}),
    });

    const text = await response.text();
    let json = null;
    try {
      json = JSON.parse(text);
    } catch {
      // Left null; callers report `text` instead.
    }

    return { ok: response.ok, status: response.status, json, text };
  }

  const listed = await api('GET', '/api/v1/pages?limit=5000');
  if (!listed.ok) {
    console.error(`Page list failed: ${listed.status} ${listed.text.slice(0, 300)}`);
    return 1;
  }

  const remotePages = listed.json.pages;
  const localPages = readCommittedPages();
  const { inSync, localAhead, diverged, localOnly, remoteOnly, unmirrorable } = classify(remotePages, localPages);

  const report = (label, names) =>
    console.log(`${label}: ${names.length}${names.length > 0 ? ` -> ${names.join(', ')}` : ''}`);

  console.log(`${remotePages.length} pages on the wiki, ${localPages.size} committed locally`);
  console.log(`in sync: ${inSync.length}`);
  report('local ahead', localAhead.map((entry) => entry.name));
  report('diverged (resolve by hand)', diverged.map((entry) => entry.name));
  report('local only (never uploaded)', localOnly);
  report('wiki only (never downloaded)', remoteOnly);
  report('cannot be mirrored (name is one file here)', unmirrorable);

  if (unmirrorable.length > 0) {
    console.log('\nThose page names differ only by case, so this filesystem cannot hold both');
    console.log('files. They have no local copy on purpose; the download skips them for the same');
    console.log('reason. Renaming one on the wiki, or deleting it, is the only way to mirror it.');
  }

  if (diverged.length > 0) {
    console.log('\nA diverged page holds content that was never committed here — someone edited it');
    console.log('in the browser. Read the page, merge it into the local file, commit, then sync.');
  }

  if (!apply) {
    console.log('\nReport only. Pass --apply --comment="..." to upload the local-ahead pages.');
    return 0;
  }

  const { creatable, refused } = selectCreations(localOnly, create);
  for (const name of refused) {
    console.log(`\nSKIP ${name}: not local-only (the wiki has it, or no committed file has that name).`);
  }

  const targets = [
    ...localAhead.filter((entry) => !only || only.includes(entry.name)),
    ...creatable.map((name) => ({ name, file: name })),
  ];
  if (only) {
    for (const name of only.filter((n) => !localAhead.some((entry) => entry.name === n))) {
      console.log(`\nSKIP ${name}: not local-ahead (in sync, diverged, or not a page).`);
    }
  }

  if (targets.length === 0) {
    console.log('\nNothing to upload.');
    return 0;
  }

  console.log('');
  let failures = 0;

  for (const target of targets) {
    const path = `/api/v1/page/${encodeURIComponent(target.name)}`;

    // Re-read immediately before saving: the revision goes back with the save, so a page
    // edited between the listing and now is rejected as a 409 rather than overwritten. A page
    // being created has no revision yet, so 404 here means revision 0, and a page someone made
    // since the listing fails the same way.
    const creating = creatable.includes(target.name);
    const current = creating ? null : await api('GET', path);
    if (current && !current.ok) {
      console.log(`FAIL ${target.name}: read ${current.status} ${current.text.slice(0, 200)}`);
      failures += 1;
      continue;
    }
    const baseRevision = current ? current.json.revision : 0;

    const local = localPages.get(target.file);
    const saved = await api('POST', path, {
      revision: baseRevision,
      text: local,
      comment,
      minorEdit,
    });

    if (!saved.ok) {
      console.log(`FAIL ${target.name}: save ${saved.status} ${saved.text.slice(0, 200)}`);
      failures += 1;
      continue;
    }

    const verified = await api('GET', path);
    if (!verified.ok || !hashMatches(local, verified.json.contentHash)) {
      console.log(`FAIL ${target.name}: saved but the wiki does not hold the local content`);
      failures += 1;
      continue;
    }

    console.log(`OK   ${target.name} r${baseRevision} -> r${verified.json.revision}${minorEdit ? ' (minor)' : ''}`);
  }

  if (failures > 0) {
    console.error(`\n${failures} page(s) failed.`);
    return 1;
  }

  return 0;
}

const invokedDirectly = process.argv[1] !== undefined
  && pathToFileURL(process.argv[1]).href === import.meta.url;

if (invokedDirectly) {
  process.exitCode = await main(process.argv.slice(2));
}
