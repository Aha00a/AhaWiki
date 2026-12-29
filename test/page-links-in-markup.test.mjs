// The engine writes AhaMark of its own -- a list of pages, a heading with a value in it -- and a name
// goes into it through logics.wikis.WikiSnippet, which writes the form of a link that can hold it.
//
// Until 2026-12-26 eight places wrote `["$name"]` by themselves. A page may be called
// `[[Html(<img src=x onerror=...>)]]`, and `["[[Html(...)]]"]` is that macro: every list that named the
// page ran its script. HostileTextSpec draws such names in every place it knows of; this file reads
// the sources, for the one that is written next.
import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import { execFileSync } from 'node:child_process';

const sources = () => execFileSync('git', ['ls-files', 'app/*.scala'], { encoding: 'utf8' }).split('\n').filter(Boolean);

// `["$name"`, `["${name}"`, `[$name`: a single bracket, so not a macro and not a block.
const linkOfAVariable = /(?<!\[)\[\\?"?\$[A-Za-z{]/;

// What stands in each is not a name somebody typed.
const written = [
  ['app/logics/DefaultPageLogic.scala', '= [$y]-$m'], // the year and the month of a month's page
  ['app/logics/DefaultPageLogic.scala', 's"""["$value" $value]"""'], // a value that is an address, looked at first
  ['app/logics/wikis/macros/MacroInlineDays.scala', 's"== [${p.name}] $weekday"'], // the pages of a month's days
  ['app/logics/wikis/macros/MacroNavigation.scala', '.map(name => s"[$name]")'], // the author's own words in the macro
  ['app/logics/wikis/OpeningHours.scala', '[$ShortDays]+'], // the letters of the days, in a pattern
  // A link an author wrote, written again to the name its page was moved to: the name has no mark of
  // markup in it (WikiSnippet.holdsNoMarkup), and what comes of it is read back before it is kept.
  ['app/logics/wikis/LinkRename.scala', 'private def plain('],
  ['app/logics/wikis/LinkRename.scala', 'private def barred('],
  ['app/logics/wikis/LinkRename.scala', 'private def quoted('],
];

test('only WikiSnippet writes a link around a name', () => {
  const found = sources()
    .filter((file) => file !== 'app/logics/wikis/WikiSnippet.scala')
    .flatMap((file) => fs.readFileSync(file, 'utf8').split(/\r?\n/)
      .map((line, i) => ({ file, line, at: `${file}:${i + 1}` }))
      .filter(({ line }) => linkOfAVariable.test(line) && !/^\s*(\/\/|\*|\/\*)/.test(line)));
  const others = found.filter(({ file, line }) => !written.some(([known, text]) => known === file && line.includes(text)));
  assert.deepEqual(others.map(({ at, line }) => `${at} ${line.trim()}`), [], 'write it with WikiSnippet.pageLink');
  // The list above names nothing that is gone.
  for (const [file, text] of written) assert.ok(found.some((each) => each.file === file && each.line.includes(text)), `${file} no longer writes ${text}`);
});
