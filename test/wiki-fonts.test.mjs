// scripts/lib/wiki-fonts.mjs has the tools that draw the wiki's pages -- the harness runner, the
// stylesheet comparison and the two sweeps -- get its fonts blocking rather than optional, so that
// a page is drawn in them and not in whatever the machine falls back to. What can go wrong without
// a browser is the rewriting: a fonts.css that comes to say its font-display another way would be
// passed through as it is, and the tools would go back to measuring fallbacks without a word. The
// holding of the request needs a browser and is not here.
import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';
import { blockingFonts, fontsCssPath, isFontsCss } from '../scripts/lib/wiki-fonts.mjs';

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');
const fontsCss = fs.readFileSync(path.join(root, ...fontsCssPath.split('/')), 'utf8');
const count = (text, pattern) => (text.match(pattern) || []).length;

test('every face of the fonts.css in the repository is made blocking', () => {
  const faces = count(fontsCss, /@font-face/g);
  assert.ok(faces > 0, 'fonts.css has no @font-face');
  assert.equal(count(fontsCss, /font-display: optional;/g), faces, 'a face of fonts.css says its font-display another way: blockingFonts would leave it optional');
  const rewritten = blockingFonts(fontsCss);
  assert.equal(count(rewritten, /font-display: block;/g), faces);
  assert.equal(count(rewritten, /optional/g), 0);
});

test('nothing but font-display changes', () => {
  assert.equal(blockingFonts(fontsCss).replace(/font-display: block;/g, 'font-display: optional;'), fontsCss);
});

test('the fonts.css a page links is known with or without its version query, and nothing else is', () => {
  assert.ok(isFontsCss('https://ahawiki.net/public/vendor/fonts/fonts.css'));
  assert.ok(isFontsCss('https://ahawiki.net/public/vendor/fonts/fonts.css?v=499c6a9fb8'));
  assert.ok(!isFontsCss('https://ahawiki.net/public/less.css?v=1'));
  assert.ok(!isFontsCss('https://ahawiki.net/public/vendor/fonts/files/nanum-gothic-coding-0-400-normal.woff2'));
});
