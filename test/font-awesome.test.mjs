// The pages draw Font Awesome's icons from small fonts of just the icons the engine uses, with the
// full fonts behind them for any other (scripts/lib/font-awesome-icons.mjs says why). Those small
// fonts are made by `npm run vendor` from the engine's source; this says, by name, when the
// source uses an icon they do not hold -- which would not break a page, but quietly send it the
// full 156kB font again. test/manual/font-awesome draws them in a browser.
import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';
import { codePointsByFace, faces, iconCatalogue, usedIcons, usedStylesheet } from '../scripts/lib/font-awesome-icons.mjs';

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');
const fa = path.join(root, 'public/vendor/font-awesome');
const read = (file) => fs.readFileSync(path.join(root, file), 'utf8');

test('every fa- class in the source is an icon of this Font Awesome, or a modifier', () => {
  assert.deepEqual(usedIcons(root).unknown, []);
});

test('the small fonts hold exactly the icons the source uses -- else run npm run vendor', () => {
  const { icons } = usedIcons(root);
  const committed = JSON.parse(fs.readFileSync(path.join(fa, 'used.json'), 'utf8'));
  assert.deepEqual(committed.faces, codePointsByFace(icons));
  assert.deepEqual(committed.icons, Object.fromEntries(icons.map((icon) => [icon.name, icon.unicode])));
  for (const face of faces) {
    if (committed.faces[face.file].length) assert.ok(fs.existsSync(path.join(fa, 'webfonts', `${face.file}.used.woff2`)), face.file);
  }
});

test('used.css puts each small font first for its code points only', () => {
  const { icons } = usedIcons(root);
  assert.equal(fs.readFileSync(path.join(fa, 'css/used.css'), 'utf8'), usedStylesheet(codePointsByFace(icons)));
});

test('the page templates link used.css right after all.min.css', () => {
  for (const template of ['app/views/_baseSkeleton.scala.html', 'app/views/Admin/_baseAdmin.scala.html']) {
    const lines = read(template).split('\n').filter((line) => line.includes('font-awesome/css/'));
    assert.equal(lines.length, 2, template);
    assert.match(lines[0], /all\.min\.css/, template);
    assert.match(lines[1], /used\.css/, template);
  }
});

test('a stylesheet that draws an icon by its code point names the family the small fonts are in', () => {
  // all.min.css also declares "Font Awesome 5 Free" and "FontAwesome", for older names, from the
  // full fonts; used.css puts small fonts in front of the current family only.
  for (const file of fs.readdirSync(path.join(root, 'app/assets')).filter((f) => f.endsWith('.less'))) {
    assert.doesNotMatch(read(`app/assets/${file}`), /"Font Awesome 5|"FontAwesome"/, file);
  }
});

test('names are found whole, by alias too, and a name built at run time is listed by hand', () => {
  const catalogue = iconCatalogue(root);
  assert.equal(catalogue.get('edit').name, 'pen-to-square', 'an old name is an alias of the new');
  const names = usedIcons(root).icons.map((icon) => icon.name);
  assert.ok(names.includes('pen-to-square'));
  assert.ok(names.includes('sort-up') && names.includes('sort-down'), 'the admin screen builds these with ${...}');
  assert.ok(!names.includes('fw') && !names.includes('spin'), 'modifiers are no icons');
});
