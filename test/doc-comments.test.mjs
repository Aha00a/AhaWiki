// A doc comment with only blank lines between it and the next doc comment documents nothing: Scala
// and JSDoc give a definition the doc comment nearest it, and the first is left over.
//
// It happens when a definition is put in above another and lands between that one and its doc
// comment. On 2026-12-21 `ApiV1.query` went in so, and for a day the explanation of `search` --
// what it reads, why its limit is 100 -- sat above `query`, where a reader of `search` would not
// look and a reader of `query` was told about something else. A whole-repository look found no
// other.
import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import { execFileSync } from 'node:child_process';

const files = execFileSync('git', ['ls-files', '*.scala', '*.js', '*.mjs', '*.java'], { encoding: 'utf8' })
  .split('\n')
  .filter((f) => f && !f.includes('/vendor/') && !f.startsWith('public/js/babel/') && !f.includes('.min.'));

// The 1-based lines of each doc comment that the next doc comment follows with only blank lines
// between, as `file:line -> line`.
export const leftOver = (name, text) => {
  const lines = text.split('\n');
  const found = [];
  let lastDocEnd = -1;
  let inDoc = false;
  for (let i = 0; i < lines.length; i++) {
    const t = lines[i].trim();
    if (!inDoc && t.startsWith('/**') && !t.startsWith('/***')) {
      if (lastDocEnd >= 0 && lines.slice(lastDocEnd + 1, i).every((l) => l.trim() === '')) {
        found.push(`${name}:${lastDocEnd + 1} -> ${i + 1}`);
      }
      inDoc = !t.includes('*/', 3);
      if (!inDoc) lastDocEnd = i;
      continue;
    }
    if (inDoc) {
      if (t.includes('*/')) {
        inDoc = false;
        lastDocEnd = i;
      }
      continue;
    }
    if (t !== '') lastDocEnd = -1;
  }
  return found;
};

test('finds a doc comment the next one follows with only blank lines between', () => {
  const text = [
    '  /** What search does. */',
    '',
    '  /**',
    '   * What query does.',
    '   */',
    '  def query = 1',
    '',
    '  /** Documents a definition. */',
    '  def search = 2',
  ].join('\n');
  assert.deepEqual(leftOver('A.scala', text), ['A.scala:1 -> 3']);
});

test('every doc comment documents the definition after it', () => {
  const found = files.flatMap((f) => leftOver(f, fs.readFileSync(f, 'utf8')));
  assert.deepEqual(found, [], 'move each doc comment to the definition it describes');
});
