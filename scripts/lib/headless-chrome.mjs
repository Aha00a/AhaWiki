// Headless Chrome, driven over its DevTools protocol with Node's own WebSocket and nothing else.
// What browser-sweep.mjs and compare-stylesheets.mjs share: finding Chrome, starting it with a
// fresh profile, talking to its first page, and the list of a site's pages. It was the first half
// of browser-sweep.mjs until 2026-11-26, when a second script needed the same forty lines.
import { spawn } from 'node:child_process';
import { existsSync, mkdirSync, mkdtempSync, readdirSync, readFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';

export const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

/** How long a command waits for Chrome's answer unless it says otherwise. */
export const answerMs = 30000;

/** Whether `text` is a site's address and nothing after it: https://ahawiki.net, no path. */
export const isOrigin = (text) => /^https?:\/\/[^/]+$/.test(text || '');

/** Says why and exits 2: the status of a script that could not run, as against one that found something. */
export function cannotRun(message) {
  console.error(message);
  process.exit(2);
}

/** Chrome's path: the one at $CHROME, or at its usual install path. Undefined when there is none. */
export function findChrome() {
  return [
    process.env.CHROME,
    'C:/Program Files/Google/Chrome/Application/chrome.exe',
    'C:/Program Files (x86)/Google/Chrome/Application/chrome.exe',
    '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome',
    '/usr/bin/google-chrome',
    '/usr/bin/chromium',
  ].find((p) => p && existsSync(p));
}

/** The paths to open: one per line of `pathsFile` (/w/FrontPage), or every page the site lists. */
export async function sitePaths(origin, pathsFile) {
  if (pathsFile) return readFileSync(pathsFile, 'utf8').split(/\r?\n/).filter(Boolean);
  const names = await (await fetch(`${origin}/api/pageNames`)).json();
  return names.map((name) => `/w/${encodeURIComponent(name)}`);
}

// Chrome writes the port it picked to DevToolsActivePort in the profile once it listens. On Windows
// the file can be locked while Chrome is still writing it -- EBUSY, seen when three sweeps started
// at once -- so a failed read is retried like a missing file.
async function devtoolsPort(profile) {
  const file = join(profile, 'DevToolsActivePort');
  for (let i = 0; i < 150; i++) {
    try {
      const port = Number(readFileSync(file, 'utf8').split('\n')[0]);
      if (port) return port;
    } catch { /* not there yet, or still being written */ }
    await sleep(100);
  }
  throw new Error('Chrome did not open a DevTools port');
}

/**
 * What `start` resolves to, asked a second time when the first fails. The first failure is said on
 * stderr, so a Chrome that needs two goes is seen rather than hidden; the second one is thrown.
 */
export async function startTwice(start, say = console.error) {
  try {
    return await start();
  } catch (e) {
    say(`Chrome did not start (${e.message}); starting it once more.`);
    return start();
  }
}

// Where every profile is made and nothing else is, so that what is left in it can be removed.
const profilesFolder = join(tmpdir(), 'ahawiki-headless-chrome');

/** Removes a profile. One that a Chrome still holds stays, for a later start to remove. */
function removeProfile(profile) {
  try { rmSync(profile, { recursive: true, force: true }); } catch { /* still held */ }
}

/** Whether a process is running. One that is not ours to signal is. */
function isRunning(pid) {
  try {
    process.kill(pid, 0);
    return true;
  } catch (e) {
    return e.code === 'EPERM';
  }
}

/**
 * Removes the profiles in `folder` whose script has ended: a profile's name begins with the number of
 * its script's process. A script that was cut off has not removed its own, and one may end before its
 * Chrome does. Until 2026-12-27 both kinds stayed, and in a day and a half came to 12.5GB.
 */
export function removeLeftProfiles(folder) {
  for (const name of readdirSync(folder)) {
    const script = parseInt(name, 10);
    if (script && !isRunning(script)) removeProfile(join(folder, name));
  }
}

/** One go at starting Chrome: its connection to the first page, and stop(). */
async function startChrome(chromePath, profilePrefix, args) {
  const profile = mkdtempSync(join(profilesFolder, `${process.pid}-${profilePrefix}`));
  const chrome = spawn(chromePath, [
    '--headless=new', '--remote-debugging-port=0', `--user-data-dir=${profile}`, ...args,
  ], { stdio: 'ignore' });
  // Its profile can be removed once it has ended and not before. On a busy computer, at the lowest
  // priority, that is 7 to 33 seconds after it is told to: longer than a script should wait for it.
  const ended = new Promise((resolve) => chrome.once('exit', () => { removeProfile(profile); resolve(); }));
  const stop = async (signal) => {
    chrome.kill(signal);
    await Promise.race([ended, sleep(500)]);
  };
  try {
    const port = await devtoolsPort(profile);
    const target = (await (await fetch(`http://127.0.0.1:${port}/json/list`)).json()).find((t) => t.type === 'page');
    const ws = new WebSocket(target.webSocketDebuggerUrl);
    await new Promise((resolve, reject) => {
      ws.addEventListener('open', resolve, { once: true });
      ws.addEventListener('error', () => reject(new Error('no connection to its first page')), { once: true });
    });
    return { ws, stop };
  } catch (e) {
    // Not SIGTERM: a Chrome that hangs while starting does not act on it, and was still there when
    // the CI job that gave up on it ended.
    await stop('SIGKILL');
    throw e;
  }
}

/**
 * Starts Chrome with a fresh profile and a DevTools port of its own choosing, and connects to its
 * first page. The profile is removed when that Chrome has ended, or by a later start. One that does
 * not come up is killed and started once more, with another profile: a CI runner's Chrome hung so
 * twice in December 2026, and the job failed without opening a harness. Throws when there is no
 * Chrome or the second does not come up either; nothing is left running then.
 *
 * `width` and `height` are the window's. Chrome does not make a window narrower than about 500px;
 * a script that wants a phone's width asks for it with Emulation.setDeviceMetricsOverride.
 * `domains` are the protocol domains to switch on: what they report is what `events` holds.
 * `flags` are more of Chrome's own, for the one script that needs one: harnesses.mjs lets pages
 * open windows, which a page under test does.
 */
export async function openHeadlessChrome({ profilePrefix, width, height, domains, flags = [] }) {
  const chromePath = findChrome();
  if (!chromePath) throw new Error('Chrome not found; set CHROME to its path.');
  mkdirSync(profilesFolder, { recursive: true });
  removeLeftProfiles(profilesFolder);

  const { ws, stop } = await startTwice(() => startChrome(chromePath, profilePrefix, [
    '--no-first-run', '--no-default-browser-check', '--disable-extensions', `--window-size=${width},${height}`,
    ...flags,
    'about:blank',
  ]));

  let nextId = 0;
  const waiting = new Map();
  let events = [];
  ws.addEventListener('message', (ev) => {
    const m = JSON.parse(ev.data);
    if (m.id && waiting.has(m.id)) { waiting.get(m.id)(m); waiting.delete(m.id); }
    else if (m.method) events.push(m);
  });
  // Every command has a deadline. A page whose script holds the renderer can leave a navigation
  // unanswered, and without one the whole run waited on it. A command that ran out of time
  // resolves to { timedOut: true }.
  const send = (method, params = {}, timeoutMs = answerMs) => new Promise((resolve) => {
    const id = ++nextId;
    const timer = setTimeout(() => { waiting.delete(id); resolve({ timedOut: true }); }, timeoutMs);
    waiting.set(id, (m) => { clearTimeout(timer); resolve(m); });
    ws.send(JSON.stringify({ id, method, params }));
  });
  for (const domain of domains) await send(`${domain}.enable`);

  return {
    send,
    /** What Chrome has reported since the last open(). */
    get events() { return events; },
    /**
     * Goes to `url` and waits for its load event, up to `loadMs`. `answered` is false when the
     * navigation itself got no answer in `answerMs`; `loaded`, when the load event did not come.
     */
    async open(url, loadMs) {
      events = [];
      const started = Date.now();
      const navigation = await send('Page.navigate', { url });
      const loaded = () => events.some((e) => e.method === 'Page.loadEventFired');
      while (Date.now() - started < loadMs && !loaded()) await sleep(100);
      return { answered: !navigation.timedOut, loaded: loaded() };
    },
    /** Runs an expression in the page and returns its value, or { error } when it threw or timed out. */
    async evaluate(expression, timeoutMs = 60000) {
      const answer = await send('Runtime.evaluate', { expression, awaitPromise: true, returnByValue: true }, timeoutMs);
      if (answer.timedOut) return { error: 'timed out' };
      const thrown = answer.result && answer.result.exceptionDetails;
      if (thrown) return { error: `${thrown.text} ${(thrown.exception?.description || '').split('\n')[0]}`.trim() };
      return answer.result ? answer.result.result.value : { error: 'no result' };
    },
    async close() {
      ws.close();
      await stop();
    },
  };
}
