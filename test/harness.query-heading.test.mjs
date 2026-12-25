// The harnesses under test/manual/ draw copies of what the server writes, and a copy does not hear
// when the server changes. Each says «change both together» beside its copy, and that was not
// enough once: a #!Query table's rating column has been headed by a star since 2026-12-19
// (InterpreterQuery.heading), and test/manual/rating-edit/ went on writing the word until
// 2026-12-25. Its checks all passed, on a rating column wider than a reader's -- its phone's table
// was 556px wide where a reader's is 489px.
//
// This reads the heading out of the source and asks every harness's copies for it. It is one
// heading, not the whole of a copy: the rest is still kept in step by hand.
import assert from 'node:assert/strict';
import { existsSync, readFileSync, readdirSync } from 'node:fs';
import { test } from 'node:test';

const root = new URL('..', import.meta.url);
const read = (path) => readFileSync(new URL(path, root), 'utf8');

const sourcePath = 'app/logics/wikis/interpreters/InterpreterQuery.scala';
// s"""<th class="ratingHeading" title="$prop" aria-label="$prop">★</th>"""
const templates = [...read(sourcePath).matchAll(/s"""(<th class="ratingHeading"[\s\S]*?<\/th>)"""/g)].map((m) => m[1]);
const heading = (templates[0] || '').replaceAll('$prop', 'ratingValue');

const harnesses = readdirSync(new URL('test/manual/', root))
  .map((name) => `test/manual/${name}/index.html`)
  .filter((path) => existsSync(new URL(path, root)));

/** Whether the table that `index` is in is a map's: the nearer of the two wrappers before it. */
const inMap = (html, index) => html.lastIndexOf('class="interpreterMap"', index) > html.lastIndexOf('class="InterpreterQuery"', index);

test('the source writes the rating heading in one place, where this looks for it', () => {
  assert.equal(templates.length, 1, `${sourcePath} no longer writes one <th class="ratingHeading"> as a s"""…""" string; this test reads it from there`);
  assert.match(heading, /^<th class="ratingHeading"[^>]*>[^<]+<\/th>$/);
});

test('a harness that copies a rating heading copies the one the server writes', () => {
  const found = [];
  for (const path of harnesses) {
    for (const m of read(path).matchAll(/<th[^>]*\bratingHeading\b[^>]*>[\s\S]*?<\/th>/g)) {
      found.push(path);
      assert.equal(m[0], heading, `${path} writes a rating heading the server does not (${sourcePath})`);
    }
  }
  // If no harness had one, the pattern above would be asking nothing.
  assert.ok(found.includes('test/manual/rating-edit/index.html'), 'test/manual/rating-edit/ has rating headings, and none was found');
});

test('no harness heads a #!Query table view\'s rating column by the property\'s name', () => {
  for (const path of harnesses) {
    const html = read(path);
    for (const m of html.matchAll(/<th>ratingValue<\/th>/g)) {
      // A map's table keeps the name: Wiki/map.scala.html writes its headings as `show` has them.
      assert.ok(inMap(html, m.index), `${path} heads a table view's rating column «ratingValue»; the server writes ${heading}`);
    }
  }
});
