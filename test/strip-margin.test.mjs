// A text the code writes over several lines, each after a `|`, is sm"""...""" (com.aha00a.commons.Implicits),
// not s"""...""".stripMargin. That one takes the margin off when the values are in already, and so takes
// it off the values too: a line of one that begins with a bar loses the bar. From 2026-04-27 to 12-27
// every block of a page was drawn so, and a shell's `  | sort` stood there as ` sort`.
//
// Whether a value can hold such a line is not to be seen where it is put in -- it may be a page's whole
// text, drawn -- so nothing under app/ writes the other, whatever its values are.
import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import { execFileSync } from 'node:child_process';

const definition = 'app/com/aha00a/commons/Implicits.scala';
const sources = execFileSync('git', ['ls-files', '--cached', '--others', '--exclude-standard', 'app'], { encoding: 'utf8' })
  .split('\n').filter((path) => path.endsWith('.scala') || path.endsWith('.scala.html'))
  .filter((path) => path !== definition && fs.existsSync(path));

const strippedLate = (source) => source.split('\n')
  .map((line, i) => ({ line: line.trim(), number: i + 1 }))
  .filter(({ line }) => !/^(\/\/|\*|\/\*|@\*)/.test(line) && /\bstripMargin\b/.test(line));

test('no text under app/ has its margin taken off after its values are in', () => {
  assert.ok(sources.length > 200, `${sources.length} sources`);
  assert.deepEqual(sources.flatMap((path) => strippedLate(fs.readFileSync(path, 'utf8')).map(({ line, number }) => `${path}:${number} ${line}`)), []);
  const written = sources.filter((path) => /\bsm"""/.test(fs.readFileSync(path, 'utf8'))).length;
  assert.ok(written > 10, `${written} sources write one the other way`);
  assert.match(fs.readFileSync(definition, 'utf8'), /def sm\(/);
});

test('the ways it is written otherwise are seen', () => {
  for (const line of ['  |</div>""".stripMargin', '  |</tr>""".stripMargin.replaceAll("\\n", "")', 'text.stripMargin', '|a""" stripMargin', "x.stripMargin('#')"])
    assert.equal(strippedLate(line).length, 1, line);
  for (const line of ['  |</div>"""', '// s"""...""".stripMargin', ' * `.stripMargin` takes', 'val stripMargins = 1'])
    assert.equal(strippedLate(line).length, 0, line);
});
