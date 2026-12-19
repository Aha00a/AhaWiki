// Which Font Awesome icons the engine draws, read from its own source and resolved through the
// package's metadata. scripts/vendor.mjs makes small fonts of just these (public/vendor/
// font-awesome/webfonts/*.used.woff2) and test/font-awesome.test.mjs checks them against it.
//
// Why: a page took the whole solid font, 156kB, for some 90 of its 1,400 icons; a first visit
// on a phone was 506kB, a third of it Font Awesome (2026-12-19). The full fonts stay, as the
// fallback for any icon not in the small ones -- an author's own <i class="fa-..."> -- which a
// browser fetches only for a page that draws one (unicode-range; css/used.css).
import { readdirSync, readFileSync, statSync } from 'node:fs';
import path from 'node:path';

/** Where the engine's own source is. Built bundles (public/js/babel) are made from app/assets/js. */
const roots = [
  { dir: 'app', files: /\.(scala|html|less|jsx?)$/ },
  { dir: 'public/js', files: /\.js$/, skip: /^public\/js\/babel\// },
];

/**
 * Icons whose names are built at run time, so that no source holds them whole: the admin
 * screen's sort arrow is `fa-sort-${sortDir === "asc" ? "up" : "down"}`.
 */
export const builtAtRunTime = ['sort-up', 'sort-down'];

/** The `fa-` classes that change how an icon is drawn rather than which one it is. */
export const modifiers = new Set([
  'fw', 'spin', 'spin-pulse', 'spin-reverse', 'pulse', 'beat', 'fade', 'beat-fade', 'bounce', 'flip', 'shake',
  'solid', 'regular', 'brands', 'classic', 'sharp', 'border', 'inverse', 'pull-left', 'pull-right',
  'lg', 'xs', 'sm', 'xl', '2xs', '2xl', '1x', '2x', '3x', '4x', '5x', '6x', '7x', '8x', '9x', '10x',
  'ul', 'li', 'stack', 'stack-1x', 'stack-2x', 'rotate-90', 'rotate-180', 'rotate-270', 'rotate-by',
  'flip-horizontal', 'flip-vertical', 'flip-both', 'width-auto', 'sr-only', 'sr-only-focusable',
]);

/** The three fonts, by the style the metadata names, and the face each is in all.min.css. */
export const faces = [
  { file: 'fa-solid-900', style: 'solid', family: 'Font Awesome 6 Free', weight: 900 },
  { file: 'fa-regular-400', style: 'regular', family: 'Font Awesome 6 Free', weight: 400 },
  { file: 'fa-brands-400', style: 'brands', family: 'Font Awesome 6 Brands', weight: 400 },
];

/** A whole `fa-name` in a text; `fa-sort-${...}` is not one. */
const nameIn = /(?<![\w-])fa-([a-z0-9]+(?:-[a-z0-9]+)*)(?![\w$-])/g;
/** An icon a stylesheet draws by its code point: `content: "\f35d"`. */
const codePointIn = /content:\s*["']\\(f[0-9a-f]{3}|e[0-9a-f]{3})["']/gi;

function filesUnder(root, dir, test, skip) {
  const out = [];
  const walk = (relative) => {
    for (const name of readdirSync(path.join(root, relative))) {
      const file = path.posix.join(relative, name);
      if (skip && skip.test(file)) continue;
      if (statSync(path.join(root, file)).isDirectory()) walk(file);
      else if (test.test(name)) out.push(file);
    }
  };
  walk(dir);
  return out.sort();
}

/** The package's icons: every name and alias, to the canonical name, its code point and free styles. */
export function iconCatalogue(root) {
  const metadata = JSON.parse(readFileSync(path.join(root, 'node_modules/@fortawesome/fontawesome-free/metadata/icon-families.json'), 'utf8'));
  const byName = new Map();
  for (const [name, icon] of Object.entries(metadata)) {
    const styles = (icon.familyStylesByLicense?.free || []).filter((s) => s.family === 'classic').map((s) => s.style);
    if (!styles.length) continue;
    const entry = { name, unicode: icon.unicode.toLowerCase(), styles };
    byName.set(name, entry);
    for (const alias of icon.aliases?.names || []) if (!byName.has(alias)) byName.set(alias, entry);
  }
  return byName;
}

/**
 * The icons the engine uses: `{ icons, unknown }`. `icons` is sorted by name, one entry per icon
 * whatever names point at it; `unknown` is every `fa-` class that is neither an icon nor a
 * modifier, with the file it is in -- a typo, or an icon of a newer Font Awesome than the one here.
 */
export function usedIcons(root) {
  const catalogue = iconCatalogue(root);
  const byUnicode = new Map([...catalogue.values()].map((icon) => [icon.unicode, icon]));
  const used = new Map();
  const unknown = [];
  const use = (icon) => used.set(icon.name, icon);
  for (const { dir, files, skip } of roots) {
    for (const file of filesUnder(root, dir, files, skip)) {
      const text = readFileSync(path.join(root, file), 'utf8');
      for (const [, name] of text.matchAll(nameIn)) {
        if (catalogue.has(name)) use(catalogue.get(name));
        else if (!modifiers.has(name)) unknown.push(`fa-${name} in ${file}`);
      }
      if (file.endsWith('.less')) {
        for (const [, code] of text.matchAll(codePointIn)) {
          const icon = byUnicode.get(code.toLowerCase());
          if (icon) use(icon);
          else unknown.push(`\\${code} in ${file}`);
        }
      }
    }
  }
  for (const name of builtAtRunTime) use(catalogue.get(name));
  return { icons: [...used.values()].sort((a, b) => a.name.localeCompare(b.name)), unknown: [...new Set(unknown)] };
}

/** The code points each small font holds: those of the used icons the font has a glyph for. */
export function codePointsByFace(icons) {
  return Object.fromEntries(faces.map((face) => [face.file,
    [...new Set(icons.filter((icon) => icon.styles.includes(face.style)).map((icon) => icon.unicode))].sort()]));
}

/** The stylesheet that puts the small fonts in front of the full ones, for their code points only. */
export function usedStylesheet(byFace) {
  const lines = [
    '/* Font Awesome, the icons the engine uses: scripts/vendor.mjs writes this, from',
    ' * scripts/lib/font-awesome-icons.mjs. A face declared after all.min.css\'s is tried first for',
    ' * the code points in its unicode-range, so a page that draws only these fetches only the small',
    ' * fonts; any other icon comes from the full font, fetched for the page that draws it. */',
  ];
  for (const face of faces) {
    const codes = byFace[face.file];
    if (!codes.length) continue;
    lines.push(`@font-face{font-family:"${face.family}";font-style:normal;font-weight:${face.weight};font-display:block;`
      + `src:url(../webfonts/${face.file}.used.woff2) format("woff2");unicode-range:${codes.map((c) => `U+${c.toUpperCase()}`).join(',')}}`);
  }
  return lines.join('\n') + '\n';
}
