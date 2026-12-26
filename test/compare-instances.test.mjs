// scripts/compare-instances.sh, run against two servers on this machine.
//
// The script reaches its server over ssh, and asks sudo and systemctl there which release each
// instance runs. Three stand-ins on PATH take their places: ssh runs what it is handed on this
// machine, and an instance's release is named after its port. A fourth keeps the script's pause
// from being waited for. Everything else is the script itself -- its curl, its sed, its report.
//
// Why it was written: the script is the check between a deploy's canary and the instance readers
// are on, and until 2026-12-25 nothing ran it but a deploy. That day it learnt to take a paths
// file, and a paths file brought two ways of calling a page «same» that it had not seen: a line
// with a letter left unescaped is answered 400 by both instances alike, and so is a name
// mistyped, 404 twice. The first is refused before anything is asked, and the second is listed.
import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { randomUUID } from 'node:crypto';
import { existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { createServer } from 'node:http';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { after, before, describe, test } from 'node:test';

const root = fileURLToPath(new URL('..', import.meta.url));

// Git's bash on Windows, by its path: the `bash` a Windows PATH finds first may be WSL's launcher.
const bash = process.platform === 'win32'
  ? ['C:/Program Files/Git/bin/bash.exe', 'C:/Program Files (x86)/Git/bin/bash.exe'].find((path) => existsSync(path))
  : 'bash';
const skip = bash ? false : 'needs Git for Windows: its bash runs the script';

const standIns = {
  // ssh <host> <command...>: the server is this machine.
  ssh: '#!/usr/bin/env bash\nshift\nexec bash -c "$*"\n',
  // sudo -n readlink -f /proc/<pid>/cwd: the release a process runs.
  sudo: '#!/usr/bin/env bash\npid="${4#/proc/}"\necho "/releases/${pid%/cwd}"\n',
  // systemctl show ahawiki@<port> -p MainPID --value: an instance's process is its port.
  systemctl: '#!/usr/bin/env bash\necho "${2#ahawiki@}"\n',
  // sleep <seconds>: noted, and over at once.
  sleep: '#!/usr/bin/env bash\necho "$1" >> "$SLEPT"\n',
};

/**
 * What an instance answers. `changed` is the new code's: one page reads otherwise, one links another
 * stylesheet. /w/Calculated-N is calculated anew by the Nth view the old instance has of it. That
 * view still draws the page as it was, as one does that sets a calculation off, and every view
 * after it, on either instance, as it is now. /w/Styled-Calculated-N links another stylesheet too.
 * `viewsOfOld` is how many views of the path the old instance has had, the one it is answering
 * among them.
 */
function answerOf(path, changed, viewsOfOld) {
  const page = (body) => ({ status: 200, body: `<html><body>\n<div id="${randomUUID()}">graph</div>\n${body}\n</body></html>\n` });
  const stylesheet = `<link rel="stylesheet" href="/public/wiki.css?v=${changed ? 'bbbbbbbbbb' : 'aaaaaaaaaa'}">`;
  const [, styled, nth] = /^\/w\/(Styled-)?Calculated-(\d)$/.exec(path) ?? [];
  if (nth) {
    const asItWas = changed ? viewsOfOld < nth : viewsOfOld <= nth;
    return page(`${styled ? stylesheet : ''}\n<p>the page as it ${asItWas ? 'was' : 'is now'}</p>`);
  }
  switch (path) {
    case '/api/pageNames': return { status: 200, body: JSON.stringify(['One', 'Two']) };
    case '/w/One': return page('<p>one</p>');
    case '/w/Two': return page(changed ? '<p>two, as the new code draws it</p>' : '<p>two</p>');
    case '/w/Styled': return page(stylesheet);
    case '/w/One?action=history': return page('<p>history of one</p>');
    case '/w/Two?action=history': return page('<p>history of two</p>');
    default: return { status: 404, body: '<html><body><p>no such page</p></body></html>\n' };
  }
}

const instances = [];
let work;

/** How often an instance was asked for a path. */
const timesAsked = (instance, path) => instance.asked.filter((url) => url === path).length;

/** An instance: a server on a port of its own that remembers what it was asked. Without `older` it is the old one. */
async function instance(older) {
  const asked = [];
  const server = createServer((request, response) => {
    asked.push(request.url);
    const { status, body } = answerOf(request.url, Boolean(older), timesAsked(older ?? { asked }, request.url));
    response.writeHead(status, { 'Content-Type': 'text/html; charset=utf-8' });
    response.end(body);
  });
  await new Promise((resolve) => server.listen(0, '127.0.0.1', resolve));
  instances.push(server);
  return { port: String(server.address().port), asked };
}

/** Two instances for one test, which nothing else asks: the old code's and the new code's. */
async function twoInstances() {
  const older = await instance();
  return { older, newer: await instance(older) };
}

before(async () => {
  if (skip) return;
  work = mkdtempSync(join(tmpdir(), 'compare-instances-'));
  for (const [name, text] of Object.entries(standIns)) writeFileSync(join(work, name), text, { mode: 0o755 });
});

after(async () => {
  await Promise.all(instances.map((server) => new Promise((resolve) => server.close(resolve))));
  if (work) rmSync(work, { recursive: true, force: true });
});

// The stand-ins go first on PATH from inside bash. Put there from outside they lose on Windows:
// Git's bash sets its own directories before what it was handed, and its ssh was the one run.
const launch = 'dir="$1"; shift; if command -v cygpath > /dev/null; then dir="$(cygpath -u "$dir")"; fi; PATH="$dir:$PATH" exec bash scripts/compare-instances.sh "$@"';

/** Runs the script on the two instances: its exit status, what it printed and how long it would have slept, each time. */
function compare({ older, newer }, ...more) {
  const slept = join(work, `slept-${randomUUID()}`).replaceAll('\\', '/');
  writeFileSync(slept, '');
  const env = { ...process.env, AHAWIKI_DEPLOY_HOST: 'the-server', SLEPT: slept };
  return new Promise((resolve, reject) => {
    const child = spawn(bash, ['-c', launch, 'compare-instances', work, older.port, newer.port, ...more], { cwd: root, env });
    const out = [], err = [];
    child.stdout.on('data', (chunk) => out.push(chunk));
    child.stderr.on('data', (chunk) => err.push(chunk));
    child.on('error', reject);
    child.on('close', (status) => resolve({ status, stdout: Buffer.concat(out).toString('utf8'), stderr: Buffer.concat(err).toString('utf8'), slept: readFileSync(slept, 'utf8') }));
  });
}

/** A paths file of these lines, as written. */
function pathsFile(text) {
  const file = join(work, `paths-${randomUUID()}.txt`).replaceAll('\\', '/');
  writeFileSync(file, text);
  return file;
}

// At the same time, as each has its two instances to itself: a run of the script is a few hundred short
// processes, and one after the other these were the longest file of `npm test` on Windows.
describe('compare-instances.sh', { concurrency: true }, () => {
  test('with a paths file it compares those paths and no others', { skip }, async () => {
    const { older, newer } = await twoInstances();
    // A blank line and a Windows line ending are not paths' business.
    const { status, stdout, stderr } = await compare({ older, newer }, 'wiki.test', pathsFile('/w/One\n/w/Two\n\n/w/Styled\r\n/w/Gone'));
    assert.equal(status, 1, stdout + stderr);
    assert.match(stdout, /^4 paths on wiki\.test: 2 same, 0 same on a second look, 0 differ between two renders of the old code, 1 differ only in their assets' versions, 1 changed$/m);
    assert.match(stdout, /on 1 path\(s\): \/w\/Two$/m);
    assert.match(stdout, /> ?<p>two, as the new code draws it<\/p>/);
    assert.ok(!older.asked.includes('/api/pageNames'), 'the site is not asked for its pages');
    assert.ok(!older.asked.some((url) => url.includes('action=history')), 'and no history is added to the paths given');
  });

  // One view in ten has its page calculated again, the comparison's own among them. Until 2026-12-27
  // a stylesheet's version that moved sent every page to a second look, whose difference counted at
  // once: the page calculated in the middle of it -- here by the old instance's fourth view -- was
  // «changed», and the one calculated between the old instance's two renders was set aside as one
  // that the old code draws two ways.
  test('a page calculated anew in the middle of the comparison is not «changed», and a stylesheet alone is no reason to look twice', { skip }, async () => {
    const { older, newer } = await twoInstances();
    const looks = {
      '/w/Styled': [2, 1],
      '/w/Styled-Calculated-1': [2, 1],
      '/w/Styled-Calculated-4': [2, 1],
      // These two read otherwise at the first look: calculated after the old instance's second render.
      '/w/Styled-Calculated-2': [4, 2],
      '/w/Calculated-2': [4, 2],
    };
    const { status, stdout, stderr, slept } = await compare({ older, newer }, 'wiki.test', pathsFile(Object.keys(looks).join('\n')));
    assert.equal(status, 0, stdout + stderr);
    assert.match(stdout, /^5 paths on wiki\.test: 0 same, 1 same on a second look, 0 differ between two renders of the old code, 4 differ only in their assets' versions, 0 changed$/m);
    assert.match(stdout, /^ {2}> <link rel="stylesheet" href="\/public\/wiki\.css\?v=bbbbbbbbbb">$/m);
    for (const [path, [old, now]] of Object.entries(looks)) {
      assert.deepEqual([timesAsked(older, path), timesAsked(newer, path)], [old, now], path);
    }
    // The second look waits for what the first set off, once.
    assert.equal(slept, '5\n');
  });

  test('a path the old instance does not answer with 200 is listed apart from «same»', { skip }, async () => {
    const { status, stdout, stderr, slept } = await compare(await twoInstances(), 'wiki.test', pathsFile('/w/One\n/w/Gone\n'));
    // Both instances refuse it alike, so nothing changed -- and nothing was learnt about it.
    assert.equal(status, 0, stdout + stderr);
    assert.match(stdout, /^2 paths on wiki\.test: 2 same,/m);
    assert.match(stdout, /^1 path\(s\) the old instance did not answer with 200/m);
    assert.match(stdout, /^ {2}404 \/w\/Gone$/m);
    assert.equal(slept, '', 'and there is nothing to wait for');
  });

  test('a line that is not a path as an address bar copies it is refused before anything is asked', { skip }, async () => {
    const { older, newer } = await twoInstances();
    // The here-document's own last line, a path without its slash, a space, a letter left unescaped.
    for (const line of ['PATHS', 'w/One', '/w/Two Words', '/w/한글']) {
      const { status, stdout, stderr } = await compare({ older, newer }, 'wiki.test', pathsFile(`/w/One\n${line}\n/w/Two\n`));
      assert.equal(status, 2, `${line}: ${stdout}${stderr}`);
      assert.ok(stderr.includes(line), `${line} is named: ${stderr}`);
      assert.equal(older.asked.length + newer.asked.length, 0, `${line}: nothing is asked of either instance`);
    }
    const empty = await compare({ older, newer }, 'wiki.test', pathsFile('\n\n'));
    assert.equal(empty.status, 2, empty.stdout + empty.stderr);
    assert.match(empty.stderr, /names no path/);
  });

  test('without a paths file it compares every page the site lists, and each page\'s history', { skip }, async () => {
    const { older, newer } = await twoInstances();
    const { status, stdout, stderr } = await compare({ older, newer }, 'wiki.test');
    assert.equal(status, 1, stdout + stderr);
    assert.match(stdout, /^4 paths on wiki\.test: 3 same, 0 same on a second look, 0 differ between two renders of the old code, 0 differ only in their assets' versions, 1 changed$/m);
    assert.equal(older.asked.filter((url) => url === '/api/pageNames').length, 1);
    assert.ok(older.asked.includes('/w/Two?action=history'));
    assert.doesNotMatch(stdout, /did not answer with 200/);
  });
});
