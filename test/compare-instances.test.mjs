// scripts/compare-instances.sh, run against two servers on this machine.
//
// The script reaches its server over ssh, and asks sudo and systemctl there which release each
// instance runs. Three stand-ins on PATH take their places: ssh runs what it is handed on this
// machine, and an instance's release is named after its port. Everything else is the script
// itself -- its curl, its sed, its report.
//
// Why it was written: the script is the check between a deploy's canary and the instance readers
// are on, and until 2026-12-25 nothing ran it but a deploy. That day it learnt to take a paths
// file, and a paths file brought two ways of calling a page «same» that it had not seen: a line
// with a letter left unescaped is answered 400 by both instances alike, and so is a name
// mistyped, 404 twice. The first is refused before anything is asked, and the second is listed.
import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { randomUUID } from 'node:crypto';
import { existsSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { createServer } from 'node:http';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { after, before, test } from 'node:test';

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
};

/** What an instance answers. `changed` is the new code's: one page reads otherwise, one links another stylesheet. */
function answerOf(path, changed) {
  const page = (body) => ({ status: 200, body: `<html><body>\n<div id="${randomUUID()}">graph</div>\n${body}\n</body></html>\n` });
  switch (path) {
    case '/api/pageNames': return { status: 200, body: JSON.stringify(['One', 'Two']) };
    case '/w/One': return page('<p>one</p>');
    case '/w/Two': return page(changed ? '<p>two, as the new code draws it</p>' : '<p>two</p>');
    case '/w/Styled': return page(`<link rel="stylesheet" href="/public/wiki.css?v=${changed ? 'bbbbbbbbbb' : 'aaaaaaaaaa'}">`);
    case '/w/One?action=history': return page('<p>history of one</p>');
    case '/w/Two?action=history': return page('<p>history of two</p>');
    default: return { status: 404, body: '<html><body><p>no such page</p></body></html>\n' };
  }
}

const instances = [];
let work;

/** An instance: a server on a port of its own that remembers what it was asked. */
async function instance(changed) {
  const asked = [];
  const server = createServer((request, response) => {
    asked.push(request.url);
    const { status, body } = answerOf(request.url, changed);
    response.writeHead(status, { 'Content-Type': 'text/html; charset=utf-8' });
    response.end(body);
  });
  await new Promise((resolve) => server.listen(0, '127.0.0.1', resolve));
  instances.push(server);
  return { port: String(server.address().port), asked };
}

let older, newer;

before(async () => {
  if (skip) return;
  work = mkdtempSync(join(tmpdir(), 'compare-instances-'));
  for (const [name, text] of Object.entries(standIns)) writeFileSync(join(work, name), text, { mode: 0o755 });
  older = await instance(false);
  newer = await instance(true);
});

after(async () => {
  await Promise.all(instances.map((server) => new Promise((resolve) => server.close(resolve))));
  if (work) rmSync(work, { recursive: true, force: true });
});

// The stand-ins go first on PATH from inside bash. Put there from outside they lose on Windows:
// Git's bash sets its own directories before what it was handed, and its ssh was the one run.
const launch = 'dir="$1"; shift; if command -v cygpath > /dev/null; then dir="$(cygpath -u "$dir")"; fi; PATH="$dir:$PATH" exec bash scripts/compare-instances.sh "$@"';

/** Runs the script on the two instances: its exit status and what it printed. */
function compare(...more) {
  const env = { ...process.env, AHAWIKI_DEPLOY_HOST: 'the-server' };
  return new Promise((resolve, reject) => {
    const child = spawn(bash, ['-c', launch, 'compare-instances', work, older.port, newer.port, ...more], { cwd: root, env });
    const out = [], err = [];
    child.stdout.on('data', (chunk) => out.push(chunk));
    child.stderr.on('data', (chunk) => err.push(chunk));
    child.on('error', reject);
    child.on('close', (status) => resolve({ status, stdout: Buffer.concat(out).toString('utf8'), stderr: Buffer.concat(err).toString('utf8') }));
  });
}

/** A paths file of these lines, as written. */
function pathsFile(text) {
  const file = join(work, `paths-${randomUUID()}.txt`).replaceAll('\\', '/');
  writeFileSync(file, text);
  return file;
}

test('with a paths file it compares those paths and no others', { skip }, async () => {
  older.asked.length = 0;
  // A blank line and a Windows line ending are not paths' business.
  const { status, stdout, stderr } = await compare('wiki.test', pathsFile('/w/One\n/w/Two\n\n/w/Styled\r\n/w/Gone'));
  assert.equal(status, 1, stdout + stderr);
  assert.match(stdout, /^4 paths on wiki\.test: 2 same, 0 same on a second look, 0 differ between two renders of the old code, 1 differ only in their assets' versions, 1 changed$/m);
  assert.match(stdout, /on 1 path\(s\): \/w\/Two$/m);
  assert.match(stdout, /> ?<p>two, as the new code draws it<\/p>/);
  assert.ok(!older.asked.includes('/api/pageNames'), 'the site is not asked for its pages');
  assert.ok(!older.asked.some((url) => url.includes('action=history')), 'and no history is added to the paths given');
});

test('a path the old instance does not answer with 200 is listed apart from «same»', { skip }, async () => {
  const { status, stdout, stderr } = await compare('wiki.test', pathsFile('/w/One\n/w/Gone\n'));
  // Both instances refuse it alike, so nothing changed -- and nothing was learnt about it.
  assert.equal(status, 0, stdout + stderr);
  assert.match(stdout, /^2 paths on wiki\.test: 2 same,/m);
  assert.match(stdout, /^1 path\(s\) the old instance did not answer with 200/m);
  assert.match(stdout, /^ {2}404 \/w\/Gone$/m);
});

test('a line that is not a path as an address bar copies it is refused before anything is asked', { skip }, async () => {
  // The here-document's own last line, a path without its slash, a space, a letter left unescaped.
  for (const line of ['PATHS', 'w/One', '/w/Two Words', '/w/한글']) {
    older.asked.length = 0;
    newer.asked.length = 0;
    const { status, stdout, stderr } = await compare('wiki.test', pathsFile(`/w/One\n${line}\n/w/Two\n`));
    assert.equal(status, 2, `${line}: ${stdout}${stderr}`);
    assert.ok(stderr.includes(line), `${line} is named: ${stderr}`);
    assert.equal(older.asked.length + newer.asked.length, 0, `${line}: nothing is asked of either instance`);
  }
  const empty = await compare('wiki.test', pathsFile('\n\n'));
  assert.equal(empty.status, 2, empty.stdout + empty.stderr);
  assert.match(empty.stderr, /names no path/);
});

test('without a paths file it compares every page the site lists, and each page\'s history', { skip }, async () => {
  older.asked.length = 0;
  const { status, stdout, stderr } = await compare('wiki.test');
  assert.equal(status, 1, stdout + stderr);
  assert.match(stdout, /^4 paths on wiki\.test: 3 same, 0 same on a second look, 0 differ between two renders of the old code, 0 differ only in their assets' versions, 1 changed$/m);
  assert.equal(older.asked.filter((url) => url === '/api/pageNames').length, 1);
  assert.ok(older.asked.includes('/w/Two?action=history'));
  assert.doesNotMatch(stdout, /did not answer with 200/);
});
