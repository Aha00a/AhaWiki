// Recompiles the stylesheets the repository commits next to their Less sources, with the lessc
// that package.json pins, the way the Dev Less page records as the one command whose output
// matches the committed files byte for byte: `lessc --source-map X.less X.css`, run from
// app/assets with nothing else on the line. Other options change the source map, and then a file
// nobody touched shows up in the diff.
//
//   node scripts/less.mjs        # recompile every listed stylesheet in place
//
// less.less was left out until 2026-12-20: it held remote `@import url()` lines for Google Fonts,
// lessc baked the day's answer into the output, and the owner's editor compiled it on save. The
// fonts come from public/vendor/fonts/ since (scripts/vendor.mjs), so it is listed like the rest,
// and the test below refuses a remote @import in any listed stylesheet.
//
// test/less.compiled.test.mjs compiles the same list into a temporary directory and fails when a
// committed .css or .css.map differs from what the .less makes. Until 2026-11-03 the only guard
// was a measurement written on the wiki page, and in the meantime kanban.css had lost its
// sourceMappingURL line and adjacent.css carried a rule at a different position than lessc puts
// it -- hand edits, each correct in effect, each a diff waiting for the next recompile.
import { spawnSync } from 'node:child_process';
import path from 'node:path';
import { fileURLToPath } from 'node:url';
import { startedDirectly } from './lib/started-directly.mjs';

const rootDir = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');
export const assetsDir = path.join(rootDir, 'app', 'assets');

/** The stylesheets: every `*.less` not named `_*`. */
export const stylesheets = ['adjacent', 'blame', 'diff', 'edit', 'gantt', 'interpreter', 'kanban', 'less', 'search', 'wiki'];

const lessc = path.join(rootDir, 'node_modules', 'less', 'bin', 'lessc');

/**
 * Compiles `<name>.less` into `<name>.css` and `<name>.css.map` in `dir`, which holds the Less
 * sources: the map's `sources` are written relative to the output, and they have to read
 * `wiki.less`, `_mixins.less`, as the committed maps do.
 */
export function compile(name, dir) {
  const result = spawnSync(process.execPath, [lessc, '--source-map', `${name}.less`, `${name}.css`], { cwd: dir, encoding: 'utf8' });
  if (result.error) throw result.error;
  // lessc 4 prints deprecation warnings for syntax the sources still use; only the exit code says whether it compiled.
  if (result.status !== 0) throw new Error(`lessc failed on ${name}.less (exit ${result.status}):\n${result.stderr}`);
}

if (startedDirectly(import.meta.url)) {
  for (const name of stylesheets) {
    compile(name, assetsDir);
    console.log(`${name}.less -> ${name}.css`);
  }
}
