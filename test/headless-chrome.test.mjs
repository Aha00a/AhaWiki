// A CI run failed without opening a harness because its Chrome hung while starting. What is held
// here is the second go: that there is one, only one, and that the first failure is not hidden.
import test from 'node:test';
import assert from 'node:assert/strict';
import { startTwice } from '../scripts/lib/headless-chrome.mjs';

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
