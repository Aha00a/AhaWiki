// An MCP server that lets an agent search, read and (if allowed) write an AhaWiki through its API.
//
//   AHAWIKI_BASE_URL=https://<wiki host>  AHAWIKI_API_KEY=<key>  node scripts/mcp.ahawiki.mjs
//
// Where the wiki is comes from the environment, because this repository is public and names no
// host. The key is the user's own API key (Dev ApiKey): the agent sees what that user can see, and
// writes only what that user may write. `AHAWIKI_MCP_WRITE=1` is what adds the write tools (save, rename, delete, upload); without
// it the agent has no way to change a page, whatever the key could do.
//
// Why this exists and what it leaves out is in the wiki page Dev Mcp.
import { readFile } from "node:fs/promises";
import path from "node:path";
import readline from "node:readline";
import { createServer } from "./lib/mcp.mjs";
import { startedDirectly } from "./lib/started-directly.mjs";
import { wikiApi } from "./lib/wiki-api.mjs";

const encode = (name) => encodeURIComponent(name);

// The type the wiki stores a file under, from its extension. The wiki keeps whatever the part
// says, and [[Attachment]] draws an image only for an image type, so a picture has to arrive as one.
const contentTypes = {
  png: "image/png", jpg: "image/jpeg", jpeg: "image/jpeg", gif: "image/gif", webp: "image/webp",
  svg: "image/svg+xml", avif: "image/avif", bmp: "image/bmp", pdf: "application/pdf", txt: "text/plain",
};
const contentTypeOf = (file) => contentTypes[path.extname(file).slice(1).toLowerCase()] ?? "application/octet-stream";

/**
 * What reading a page answered, as the tool says it: the revision, which a save needs, and the
 * text. An old revision says that it is one and which is the latest, so that its number is not
 * taken for the one to save with.
 */
export function readReport(page) {
  const old = page.latestRevision !== undefined && page.latestRevision !== page.revision;
  const head = old
    ? `revision: ${page.revision} (an old revision, saved ${page.dateTime}${page.comment ? `: ${page.comment}` : ""}; the latest is ${page.latestRevision}, and a save needs that one)`
    : `revision: ${page.revision}`;
  return `${head}\n\n${page.content}`;
}

/**
 * What a rename did, in words: whether the old name redirects, and with rewriteLinks which pages had
 * their links rewritten and which still link to the old name. Of who may read the page, only what
 * is worth saying: first, that it is anyone's to read now and was not -- for the caller to undo or to
 * tell its user at once -- and last, that the rules written for the page came with it. And its
 * attachments, when it had any.
 */
export function renameReport(renamed) {
  const count = (n, what) => n ? `${n} ${what}${n === 1 ? "" : "s"}` : "";
  const opened = renamed.openedToAnyone ? `WARNING: anyone can read ${renamed.newName} now, and could not read ${renamed.name}: the rule that kept it from them is for names like the old one. ` : "";
  const rules = renamed.permissionRules ? ` The ${count(renamed.permissionRules, "rule")} of who may read and change it, written for its own name, moved with it.` : "";
  const attachments = renamed.attachments ? ` Its ${count(renamed.attachments, "attachment")} moved with it.` : "";
  return opened + renameWords(renamed, count) + rules + attachments;
}

function renameWords(renamed, count) {
  const moved = `Renamed ${renamed.name} to ${renamed.newName}`;
  if (renamed.redirect === undefined) return `${moved}; ${renamed.name} now redirects there.`;
  const rewritten = renamed.rewritten ?? [];
  const left = [...(renamed.left ?? []), ...(renamed.leftUnnamed ? [`${renamed.leftUnnamed} you may not read`] : [])];
  const links = rewritten.length
    ? ` Rewrote ${rewritten.map(page => `${page.name} (${[count(page.links, "link"), count(page.values, "value"), count(page.rows, "map row")].filter(Boolean).join(", ")}, now revision ${page.revision})`).join(", ")}.`
    : " No page had a link or a value to rewrite.";
  return renamed.redirect
    ? `${moved}.${links} The old name is still named on ${left.join(", ")}, so ${renamed.name} redirects to the new name.`
    : `${moved}.${links} Nothing names ${renamed.name} any more, and no redirect was left there.`;
}

/**
 * The wiki's tools, over `call(method, path, body) -> parsed JSON`; a `FormData` body is sent as
 * multipart. `read` reads a local file for the upload tool. Exported so a test can feed fakes.
 */
export function wikiTools({ call, write, read = readFile }) {
  const tools = [
    {
      name: "ahawiki_search",
      description: "Search page names and text. Returns up to `limit` pages, newest first, each with the words around the first hit. Use it to find which page to read.",
      inputSchema: {
        type: "object",
        properties: {
          q: { type: "string", description: "Text to look for, in a page's name or body." },
          limit: { type: "number", description: "How many pages at most (default 20, cut at 100)." },
        },
        required: ["q"],
      },
      async run({ q, limit }) {
        const found = await call("GET", `/api/v1/search?q=${encodeURIComponent(q ?? "")}&limit=${limit ?? 20}`);
        if (found.pages.length === 0) return `No page matches "${found.q}".`;
        const lines = found.pages.map((page) => `- ${page.name} (${page.dateTime})\n  ${page.snippet}`);
        return `${lines.join("\n")}${found.truncated ? "\n(more pages match than were returned)" : ""}`;
      },
    },
    {
      name: "ahawiki_read_page",
      description: "Read one page's source (AhaMark markup) and its current revision. The revision is what ahawiki_save_page needs. With `revision`, read that old revision instead -- what the page said then; ahawiki_page_history lists a page's revisions. An old revision's number is not one to save with.",
      inputSchema: {
        type: "object",
        properties: {
          name: { type: "string", description: "The page's exact name." },
          revision: { type: "number", description: "An old revision to read. Leave out for the latest." },
        },
        required: ["name"],
      },
      async run({ name, revision }) {
        if (revision !== undefined && !(Number.isInteger(revision) && revision > 0)) throw new Error("revision must be a revision's number: ahawiki_page_history lists a page's.");
        const page = await call("GET", `/api/v1/page/${encode(name)}${revision ? `?revision=${revision}` : ""}`);
        return readReport(page);
      },
    },
    {
      name: "ahawiki_page_history",
      description: "List one page's revisions, newest first: number, when, by whom, and the comment it was saved with. Use it to find when something changed, then ahawiki_read_page with that revision to see what the page said. For the ones before the last listed, pass its number as `beforeRevision`.",
      inputSchema: {
        type: "object",
        properties: {
          name: { type: "string", description: "The page's exact name." },
          limit: { type: "number", description: "How many at most (default 50, 1000 at the most)." },
          beforeRevision: { type: "number", description: "Only the revisions before this one." },
        },
        required: ["name"],
      },
      async run({ name, limit, beforeRevision }) {
        const history = await call("GET", `/api/v1/revisions/${encode(name)}?limit=${limit ?? 50}${beforeRevision ? `&beforeRevision=${beforeRevision}` : ""}`);
        const rows = history.revisions.map((row) => `- r${row.revision} ${row.dateTime}${row.nickname ? ` ${row.nickname}` : ""}${row.isMinorEdit ? " (minor)" : ""}${row.comment ? ` — ${row.comment}` : ""}`);
        return [`latest revision: ${history.latestRevision}`, ...rows].join("\n");
      },
    },
    {
      name: "ahawiki_backlinks",
      description: "List the pages that link to a page, in name order: what [[Backlinks]] shows. Works for a page that does not exist, which is when it matters -- before deleting or renaming one, or to find who still links to one that is gone. Only pages you may read are listed. Links saved in the last moments may be missing until the wiki has recalculated the page.",
      inputSchema: {
        type: "object",
        properties: { name: { type: "string", description: "The exact name of the page linked to." } },
        required: ["name"],
      },
      async run({ name }) {
        const found = await call("GET", `/api/v1/backlinks/${encode(name)}`);
        return found.backlinks.map((page) => `- ${page.name}`).join("\n") || `No page links to "${found.name}".`;
      },
    },
    {
      name: "ahawiki_query",
      description: "Ask what a #!Query block would list, as data: the pages of a class whose #!Schema values meet conditions, with the values asked for -- e.g. the Korean films rated 8 or more. `query` is the block's text, tab-separated: the class on the first line, then `where<TAB>prop<TAB>op<TAB>value` (op: = != ~ !~ < <= > >= md, or `where<TAB>prop<TAB>has|none`), `show<TAB>prop...`, `sort<TAB>prop[<TAB>desc]`, `limit<TAB>n`. A class takes in those under it: Place finds the restaurants, whose pages say Restaurant. The first line may name several classes, with spaces between them. `class` in the place of a prop is the class a page says it is, so `where<TAB>class<TAB>=<TAB>Place` keeps only the pages that say Place themselves. Only pages you may read are listed or counted. The full grammar is the wiki page InterpreterQuery.",
      inputSchema: {
        type: "object",
        properties: { query: { type: "string", description: "The block's text: class on the first line, then its lines, cells separated by tabs." } },
        required: ["query"],
      },
      async run({ query }) {
        const found = await call("GET", `/api/v1/query?q=${encodeURIComponent(query ?? "")}`);
        if (found.pages.length === 0) return "No page matches.";
        const lines = found.pages.map((page) => {
          const values = Object.entries(page.values).map(([prop, vs]) => `${prop}: ${vs.join(", ")}`).join("; ");
          return `- ${page.name}${values ? ` -- ${values}` : ""}`;
        });
        const more = found.total > found.pages.length ? `\n(${found.total} pages match; ${found.pages.length} shown -- raise limit for more)` : "";
        return `${lines.join("\n")}${more}`;
      },
    },
    {
      name: "ahawiki_list_pages",
      description: "List pages whose name starts with a prefix, in name order, with revision, size and last change. At most `limit` (default 50), and it does not say when it stopped there. Not a search: it matches names from the start. For what changed lately, use ahawiki_recent_changes.",
      inputSchema: {
        type: "object",
        properties: {
          prefix: { type: "string", description: "Names must start with this. Empty lists everything." },
          limit: { type: "number", description: "How many at most (default 50)." },
        },
      },
      async run({ prefix, limit }) {
        const listed = await call("GET", `/api/v1/pages?prefix=${encodeURIComponent(prefix ?? "")}&limit=${limit ?? 50}`);
        return listed.pages.map((page) => `- ${page.name} (r${page.revision}, ${page.size} chars, ${page.dateTime})`).join("\n") || "No such pages.";
      },
    },
    {
      name: "ahawiki_recent_changes",
      description: "What was edited lately, newest first. Optionally only pages under a name prefix.",
      inputSchema: {
        type: "object",
        properties: {
          prefix: { type: "string", description: "Only pages whose name starts with this." },
          limit: { type: "number", description: "How many at most (default 30)." },
        },
      },
      async run({ prefix, limit }) {
        const changed = await call("GET", `/api/v1/changes?prefix=${encodeURIComponent(prefix ?? "")}&limit=${limit ?? 30}`);
        return changed.changes.map((row) => `- ${row.name} r${row.revision} ${row.dateTime}${row.comment ? ` — ${row.comment}` : ""}`).join("\n") || "No changes.";
      },
    },
  ];

  if (write) {
    tools.push({
      name: "ahawiki_save_page",
      description: "Replace a page's whole text. `revision` must be the one ahawiki_read_page returned (0 for a page that does not exist yet); if the page has changed since, the save is refused and nothing is overwritten — read it again and merge. Say in `comment` what actually changed.",
      inputSchema: {
        type: "object",
        properties: {
          name: { type: "string" },
          text: { type: "string", description: "The whole new source of the page." },
          revision: { type: "number", description: "The revision you read; 0 to create." },
          comment: { type: "string", description: "What changed, for the page history." },
          minorEdit: { type: "boolean", description: "Default true: an agent's edit is not news in the recent-changes list." },
        },
        required: ["name", "text", "revision", "comment"],
      },
      async run({ name, text, revision, comment, minorEdit }) {
        if (!Number.isInteger(revision)) throw new Error("revision is required: read the page first, and pass the revision it reported (0 to create).");
        if (!comment || !String(comment).trim()) throw new Error("comment is required: say what changed.");
        const saved = await call("POST", `/api/v1/page/${encode(name)}`, { revision, text, comment, minorEdit: minorEdit ?? true });
        return `Saved ${saved.name} as revision ${saved.revision}.`;
      },
    });
    // Delete and rename were left out until 2026-11-22 and are here by the owner's decision of that
    // day; Dev Mcp says what they still cost. Both need the revision just read, as a save does.
    tools.push({
      name: "ahawiki_rename_page",
      description: "Rename a page. The old name keeps a redirect to the new one, so links to it still arrive. The heading the page begins with is written for the new name too, when it read as the old one, with a link to a parent page kept. With `rewriteLinks` the pages that link to it, or have it as a value of a #!Schema block, are saved with those written to the new name, and when nothing names the old name any more there is no redirect either; the answer says which pages still name it. `revision` must be the one ahawiki_read_page returned; if the page changed since, nothing is renamed. Refused if a page already has the new name. Renaming back later is refused too, by that redirect, until it is deleted.",
      inputSchema: {
        type: "object",
        properties: {
          name: { type: "string", description: "The page's current exact name." },
          newName: { type: "string", description: "The name it should have." },
          revision: { type: "number", description: "The revision you read." },
          comment: { type: "string", description: "Why, for the page history." },
          rewriteLinks: { type: "boolean", description: "Also write the links to the page, and the #!Schema values and the #!Map rows that are its name, to the new name, on the pages that have them. Refused for a page more than 500 pages name. Default false." },
        },
        required: ["name", "newName", "revision", "comment"],
      },
      async run({ name, newName, revision, comment, rewriteLinks }) {
        if (!Number.isInteger(revision)) throw new Error("revision is required: read the page first, and pass the revision it reported.");
        if (!comment || !String(comment).trim()) throw new Error("comment is required: say why.");
        if (!newName || !String(newName).trim()) throw new Error("newName is required.");
        const renamed = await call("POST", "/api/v1/rename", { name, newName, revision, comment, ...(rewriteLinks ? { rewriteLinks: true } : {}) });
        return renameReport(renamed);
      },
    });
    tools.push({
      name: "ahawiki_delete_page",
      description: "Delete a page. It is kept with all its revisions and attachments, but only a site admin can restore it, so check first that nothing still needs it: ahawiki_backlinks lists the pages that link to it. `revision` must be the one ahawiki_read_page returned; if the page changed since, nothing is deleted.",
      inputSchema: {
        type: "object",
        properties: {
          name: { type: "string", description: "The page's exact name." },
          revision: { type: "number", description: "The revision you read." },
        },
        required: ["name", "revision"],
      },
      async run({ name, revision }) {
        if (!Number.isInteger(revision)) throw new Error("revision is required: read the page first, and pass the revision it reported.");
        // The API asks for confirm so that a request cannot delete by accident; calling this tool,
        // with the revision it read, is that confirmation.
        const deleted = await call("DELETE", `/api/v1/page/${encode(name)}`, { revision, confirm: true });
        return `Deleted ${deleted.name} at revision ${deleted.deletedRevision}. A site admin can restore it from Deleted Pages.`;
      },
    });
    // Behind the same switch as a save: an upload changes nothing on a page, but it is a write to
    // the wiki's storage, and the only use of one is a save that shows it.
    tools.push({
      name: "ahawiki_upload_attachment",
      description: "Upload a local file (an image, a PDF...) as an attachment of a page, and get back the [[Attachment(...)]] line that shows it. The upload alone changes nothing on the page: put that line, exactly as returned, where it belongs and save with ahawiki_save_page. Never write such a line by hand -- its path holds the upload's time, and a guessed one shows a broken image.",
      inputSchema: {
        type: "object",
        properties: {
          name: { type: "string", description: "The exact name of the page it belongs to." },
          file: { type: "string", description: "The local file's path." },
        },
        required: ["name", "file"],
      },
      async run({ name, file }) {
        if (!file || !String(file).trim()) throw new Error("file is required: the local path of the file to upload.");
        const form = new FormData();
        form.append("file", new Blob([await read(file)], { type: contentTypeOf(file) }), path.basename(file));
        const uploaded = await call("POST", `/api/v1/attachment/${encode(name)}`, form);
        return `Uploaded ${path.basename(file)} (${uploaded.contentType}) to ${name}. Put this line in the page:\n${uploaded.attachmentMacro}`;
      },
    });
  }

  return tools;
}

/** `call` for a real wiki: what it answers, and a readable error for anything but 2xx. */
export function wikiCaller({ baseUrl, apiKey, fetchImpl = fetch }) {
  const api = wikiApi(baseUrl, apiKey, fetchImpl);
  return async function call(method, path, body) {
    const { ok, status, text, json } = await api(method, path, body);
    if (!ok) throw new Error(`${status} ${json?.error ?? json?.message ?? text.slice(0, 200)}`);
    return json;
  };
}

function main() {
  const baseUrl = (process.env.AHAWIKI_BASE_URL ?? "").replace(/\/+$/, "");
  const apiKey = process.env.AHAWIKI_API_KEY;
  if (!baseUrl || !apiKey) {
    console.error("AHAWIKI_BASE_URL and AHAWIKI_API_KEY are required.");
    process.exit(1);
  }
  const write = process.env.AHAWIKI_MCP_WRITE === "1";
  const server = createServer({
    name: "ahawiki",
    version: "1.0.0",
    instructions: `Tools for one AhaWiki${write ? " (writing is enabled)" : " (read only)"}. Search to find a page, read it for its source, and write only after reading it.`,
    tools: wikiTools({ call: wikiCaller({ baseUrl, apiKey }), write }),
  });

  const lines = readline.createInterface({ input: process.stdin });
  lines.on("line", async (line) => {
    if (!line.trim()) return;
    let message;
    try {
      message = JSON.parse(line);
    } catch {
      process.stdout.write(`${JSON.stringify({ jsonrpc: "2.0", id: null, error: { code: -32700, message: "Parse error" } })}\n`);
      return;
    }
    const answer = await server.handle(message);
    if (answer) process.stdout.write(`${JSON.stringify(answer)}\n`);
  });
}

if (startedDirectly(import.meta.url)) main();
