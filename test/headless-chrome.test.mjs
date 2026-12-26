// A CI run failed without opening a harness because its Chrome hung while starting. What is held
// here is the second go: that there is one, only one, and that the first failure is not hidden.
// And which profiles a start removes: until 2026-12-27 they were left, and came to 12.5GB.
import test from 'node:test';
import assert from 'node:assert/strict';
import { spawn, spawnSync } from 'node:child_process';
import { once } from 'node:events';
import { mkdirSync, mkdtempSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { removeLeftProfiles, startTwice } from '../scripts/lib/headless-chrome.mjs';

/** A start that fails `failures` times, and what was asked and said meanwhile. */
function failing(failures) {
  const said = [];
  const seen = { asked: 0, said };
  const start = async () => {
    seen.asked += 1;
    if (seen.asked <= failures) throw new Error(`no port ${seen.asked}`);
    return 'browser';
  };
  return { seen, run: () => startTwice(start, (line) => said.push(line)) };
}

test('a Chrome that comes up is started once, and nothing is said', async () => {
  const { seen, run } = failing(0);
  assert.equal(await run(), 'browser');
  assert.deepEqual(seen, { asked: 1, said: [] });
});

test('one that does not is started once more, and the first failure is said', async () => {
  const { seen, run } = failing(1);
  assert.equal(await run(), 'browser');
  assert.equal(seen.asked, 2);
  assert.equal(seen.said.length, 1);
  assert.match(seen.said[0], /no port 1/);
});

test('there is no third go: the second failure is thrown', async () => {
  const { seen, run } = failing(2);
  await assert.rejects(run, /no port 2/);
  assert.equal(seen.asked, 2);
});

/** A folder with a profile of each name in it, for as long as `use` takes. */
async function withProfiles(names, use) {
  const folder = mkdtempSync(join(tmpdir(), 'left-profiles-'));
  try {
    for (const name of names) {
      mkdirSync(join(folder, name, 'Default'), { recursive: true });
      writeFileSync(join(folder, name, 'Default', 'Preferences'), '{}');
    }
    await use(folder);
  } finally {
    rmSync(folder, { recursive: true, force: true });
  }
}

/** The number of a process that has ended. */
const endedProcess = () => spawnSync(process.execPath, ['-e', '']).pid;

test('a start removes the profiles of scripts that have ended, and no others', async () => {
  const left = `${endedProcess()}-click-sweep-AbCd12`;
  const inUse = `${process.pid}-click-sweep-AbCd12`;
  await withProfiles([left, inUse, 'not-a-profile'], (folder) => {
    removeLeftProfiles(folder);
    assert.deepEqual(readdirSync(folder).sort(), [inUse, 'not-a-profile'].sort());
  });
});

// A process holds the folder it works in on Windows, as a Chrome that is still ending holds its
// profile; elsewhere nothing does, and both are removed.
test('a profile that is still held stays, and keeps neither the start nor the next one', async () => {
  const script = endedProcess();
  const held = `${script}-a-held-AbCd12`;
  await withProfiles([held, `${script}-b-free-AbCd12`], async (folder) => {
    const holder = spawn(process.execPath, ['-e', 'console.log(1); setInterval(() => {}, 1000)'], { cwd: join(folder, held) });
    try {
      await once(holder.stdout, 'data');
      removeLeftProfiles(folder);
      assert.deepEqual(readdirSync(folder), process.platform === 'win32' ? [held] : []);
    } finally {
      holder.kill();
      await once(holder, 'exit');
    }
    removeLeftProfiles(folder);
    assert.deepEqual(readdirSync(folder), []);
  });
});
