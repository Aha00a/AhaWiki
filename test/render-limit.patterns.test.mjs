// A pattern that goes over what someone wrote is made with `.limited` (logics.wikis.RenderLimit), not
// with `.r`: most patterns of AhaMark cost the square of a line's length, and Java's matcher asks
// nobody whether to go on. Until 2026-12-26 a text of one long line kept a thread of the server for
// good. Everything under app/logics/wikis reads such texts, so there every pattern is.
//
// What it does not see: a pattern given to a String's own split, replaceAll or matches. Those here
// read a text once; RenderLimitSpec, which draws long lines of everything, is what would find one
// that does not.
import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import { execFileSync } from 'node:child_process';

const sources = execFileSync('git', ['ls-files', '--cached', '--others', '--exclude-standard', 'app/logics/wikis'], { encoding: 'utf8' })
  .split('\n').filter((path) => path.endsWith('.scala') && fs.existsSync(path));

const unlimited = (source) => source.split('\n')
  .map((line, i) => ({ line: line.trim(), number: i + 1 }))
  .filter(({ line }) => !/^(\/\/|\*|\/\*)/.test(line))
  .filter(({ line }) => /["')]\.r\b(?!\()/.test(line) || /\bPattern\.compile\(|\bnew Regex\(/.test(line));

test('every pattern under app/logics/wikis is limited', () => {
  assert.ok(sources.length > 100, `${sources.length} sources`);
  const found = sources.flatMap((path) => unlimited(fs.readFileSync(path, 'utf8')).map(({ line, number }) => `${path}:${number} ${line}`));
  assert.deepEqual(found, []);
  const limited = sources.filter((path) => fs.readFileSync(path, 'utf8').includes('.limited')).length;
  assert.ok(limited > 20, `${limited} sources make one`);
});

test('the ways a pattern is made otherwise are seen', () => {
  for (const line of ['val a = """a+""".r', 'val a = "a".r // b', 's"(?i)${Regex.quote(q)}".r.findAllIn(s)', 'Pattern.compile("a")', '  new Regex("a")', '(a + b).r'])
    assert.equal(unlimited(line).length, 1, line);
  for (const line of ['val a = """a+""".limited', '// `"a".r`', ' * "a".r', 'a.right', 'word.replace("a", "b")', '"a".reverse'])
    assert.equal(unlimited(line).length, 0, line);
});
