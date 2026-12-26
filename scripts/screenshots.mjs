#!/usr/bin/env node
// Takes the pictures in public/img/screenshots/ again: three of ahawiki.net's example pages, which the
// README and the wiki's AhaWiki page show.
//
//   node scripts/screenshots.mjs               # the site as it is
//   node scripts/screenshots.mjs --checkout    # with this checkout's scripts and stylesheets: a change
//                                              # of look, pictured before it is deployed
//
// Look at each before committing it. public/img/screenshots/README.md says what they are.
//
// It needs Chrome, and Python with Pillow, which makes the files a quarter as large. Nobody is logged in
// here, and nobody should be: such a screen has the account's name on it.
import { spawnSync } from 'node:child_process';
import { writeFileSync } from 'node:fs';
import { join } from 'node:path';
import { baseUrl, rootDir } from './lib/ahawiki.net.mjs';
import { cannotRun, openHeadlessChrome, sleep } from './lib/headless-chrome.mjs';
import { answerInPlaceOfSite } from './lib/in-place-of-site.mjs';

// Of each page its top, so many px of it, or one thing on it, whole.
const pictures = [
  { file: 'board.png', page: '예시 작업 보드', height: 720 },
  { file: 'graph.png', page: '예시 지식 지도', element: '.aspectRatioContent' },
  { file: 'project.png', page: '예시 프로젝트 홈', height: 780 },
];
const width = 1280;
// High enough for the graph to be whole in it.
const windowHeight = 1300;
// A graph is laid out in some five seconds, in real time: with Chrome's virtual time, which these were
// taken with until 2026-12-27, the picture was of a layout not finished, its names on each other.
const drawnMs = 10000;

const flags = process.argv.slice(2);
if (flags.some((flag) => flag !== '--checkout')) cannotRun('usage: node scripts/screenshots.mjs [--checkout]');

const browser = await openHeadlessChrome({
  profilePrefix: 'screenshots-', width, height: windowHeight, domains: ['Page', 'Runtime', 'Network'], flags: ['--hide-scrollbars'],
}).catch((e) => cannotRun(String(e)));
try {
  await browser.send('Emulation.setDeviceMetricsOverride', { width, height: windowHeight, deviceScaleFactor: 1, mobile: false });
  await browser.send('Network.setExtraHTTPHeaders', { headers: { 'Accept-Language': 'ko' } });
  await answerInPlaceOfSite(browser, baseUrl, { checkout: flags.includes('--checkout') });
  const files = [];
  for (const { file, page, height, element } of pictures) {
    const { loaded } = await browser.open(`${baseUrl}/w/${encodeURIComponent(page)}`, 20000);
    if (!loaded) throw new Error(`${page} did not load`);
    await sleep(drawnMs);
    const box = element
      ? await browser.evaluate(`(() => { const box = document.querySelector(${JSON.stringify(element)}).getBoundingClientRect(); return Object.fromEntries(['x', 'y', 'width', 'height'].map((side) => [side, Math.round(box[side])])); })()`)
      : { x: 0, y: 0, width, height };
    if (box.error) throw new Error(`${page}: ${box.error}`);
    const shot = await browser.send('Page.captureScreenshot', { format: 'png', clip: { ...box, scale: 1 } });
    files.push(join(rootDir, 'public', 'img', 'screenshots', file));
    writeFileSync(files.at(-1), Buffer.from(shot.result.data, 'base64'));
    console.log(`${file}  ${box.width}x${box.height}  ${page}`);
  }
  // 256 colours, and no dots between them: these are flat screens, and lose nothing the eye finds.
  const small = 'import sys\nfrom PIL import Image\nfor f in sys.argv[1:]:\n    Image.open(f).convert("RGB").quantize(colors=256, dither=Image.Dither.NONE).save(f, optimize=True)';
  const made = spawnSync('python', ['-I', '-c', small, ...files], { encoding: 'utf8' });
  if (made.status !== 0) throw new Error(`the pictures are taken, and are as large as Chrome made them: ${made.error || made.stderr}`);
} catch (e) {
  console.error(String(e));
  process.exitCode = 1;
} finally {
  await browser.close();
}
