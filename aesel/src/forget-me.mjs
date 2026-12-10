// /delete-erase-and-forget-me — the prompt's spell, in Aesel.
//
// Two parts. The account: read what deleting it would remove (the server's
// ?preview), offer a copy first (?export), then ask for the @handle typed out,
// the terminal's three taps, before asking the server to lock the account
// and delete it after its grace period. This computer: offer, separately, to
// erase what Aesel keeps here (the sign-in, history, transcripts, settings
// and caches). That part works signed out, and it never touches a workspace
// or anything in it.
//
// It talks through `ask(prompt)`, which resolves to the next line typed or
// null when the person moves on, and `say(text, kind)`. dialogue() makes both
// from a TUI's notice function; a test passes its own.

import { existsSync, lstatSync, readdirSync, rmSync, writeFileSync } from "node:fs";
import { homedir } from "node:os";
import { dirname, isAbsolute, join, relative, resolve } from "node:path";
import { USER_AGENT } from "./ac-session.mjs";
import { dataDir, transcriptsDir } from "./paths.mjs";

export const SPELL = "delete-erase-and-forget-me";
const SITE = "https://aesthetic.computer";

// The TUI's half: what the person types next answers the question on screen.
// A slash command instead drops the question and runs as usual. Answers echo
// as notices, never as the person's messages, which a shared transcript
// would upload.
export function dialogue(notice) {
  let pending = null;
  const settle = (value) => { const resolve = pending; pending = null; resolve?.(value); };
  return {
    say: (text, kind = "notice") => notice(text, kind),
    ask(prompt) {
      settle(null);
      notice(prompt, "notice");
      return new Promise((resolve) => { pending = resolve; });
    },
    get waiting() { return pending !== null; },
    // True when the line was the answer, false when it should run as typed.
    answer(text) {
      if (!pending) return false;
      if (String(text).startsWith("/")) { settle(null); return false; }
      notice(`› ${text}`, "notice");
      settle(String(text));
      return true;
    },
    cancel: () => settle(null),
  };
}

const plural = (n, word) => `${Number(n).toLocaleString("en-US")} ${word}${n === 1 ? "" : "s"}`;
const day = (when) => new Date(when).toLocaleDateString("en-US", { year: "numeric", month: "long", day: "numeric", timeZone: "UTC" });

// The server's counts, in the words the prompt piece uses. A count this
// version does not know yet is still shown, by its own name.
const WORDS = {
  paintings: "painting", pieces: "piece", whistlegraphs: "Whistlegraph draft", tapes: "tape",
  moods: "mood", news: "news post", chat: "chat message", kidlispDeleted: "KidLisp piece",
  devices: "registered device", transcripts: "shared Aesel transcript",
};

export function describe(preview) {
  const c = preview.counts || {};
  const who = preview.handle ? `@${preview.handle}` : "your account";
  const gone = Object.entries(c)
    .filter(([key, n]) => key !== "kidlispKept" && n > 0)
    .map(([key, n]) => (WORDS[key] ? plural(n, WORDS[key]) : `${key} ${n}`));
  const lines = [
    `Deleting ${who} removes ${gone.length ? `${gone.join(", ")}, and the account itself` : "the account itself"}.`,
  ];
  if (c.kidlispKept) {
    lines.push(`It keeps ${plural(c.kidlispKept, "KidLisp piece")} without your name, because they are minted or used in other people's pieces.`);
  }
  if (preview.braincells) lines.push(`You lose ${plural(preview.braincells, "braincell")}.`);
  if (preview.handle) {
    lines.push(preview.handleGoesToSotce
      ? `${who} stays with your Sotce Net account.`
      : `Nobody can take ${who} for ${preview.handleHoldDays} days.`);
  }
  lines.push(`The account locks now and is deleted after ${preview.graceDays} days. Until then, a link we email you keeps it.`);
  return lines.join("\n");
}

const sizeOf = (bytes) =>
  bytes >= 1048576 ? `${(bytes / 1048576).toFixed(1)} MB` : bytes >= 1024 ? `${(bytes / 1024).toFixed(1)} KB` : plural(bytes, "byte");
const tilde = (path, home) => (path === home || path.startsWith(`${home}/`) ? `~${path.slice(home.length)}` : path);
const expand = (path, home) => (path === "~" ? home : path.startsWith("~/") ? join(home, path.slice(2)) : path);

function failure(error) {
  if (error?.status === 401) {
    return "The server did not accept this sign-in. If you already asked to delete the account, it is locked; the link we emailed keeps it.";
  }
  return `Could not reach Aesthetic Computer (${error?.status ? `HTTP ${error.status}` : error?.message || error}). Nothing changed.`;
}

async function call(fetch, url, init) {
  const response = await fetch(url, { ...init, signal: AbortSignal.timeout(30_000) });
  if (!response.ok) throw Object.assign(new Error(`HTTP ${response.status}`), { status: response.status });
  return response.json();
}

// ── The account ──

async function account({ session, ask, say, fetch, site, cwd, home, now }) {
  let token;
  try { token = await session.token(); }
  catch {
    say(`Not signed in, so only this computer's Aesel data can be erased here. To delete your Aesthetic Computer account, /login first, or enter ${SPELL} at aesthetic.computer.`);
    return { requested: false };
  }
  const url = `${site}/api/${SPELL}`;
  const headers = { Authorization: `Bearer ${token}`, "User-Agent": USER_AGENT, Accept: "application/json" };

  let preview;
  try { preview = await call(fetch, `${url}?preview`, { headers }); }
  catch (error) { say(failure(error), "error"); return { requested: false }; }
  say(describe(preview));

  // A copy first, in the workspace unless they name somewhere else.
  const name = `aesthetic-computer-${preview.handle || "account"}-${now().toISOString().slice(0, 10)}.json`;
  let exported = null;
  for (;;) {
    const answer = await ask(`Save a copy of what you made first? Enter saves ./${name} · type another file name · type no to skip.`);
    if (answer === null) { say("Stopped. Nothing was deleted."); return { requested: false, stopped: true }; }
    const typed = answer.trim();
    if (/^(n|no|skip)$/i.test(typed)) break;
    const file = resolve(cwd, expand(typed || name, home));
    if (existsSync(file)) { say(`${tilde(file, home)} already exists. Name a new file, or type no.`); continue; }
    try {
      const copy = await call(fetch, `${url}?export`, { headers });
      const text = `${JSON.stringify(copy, null, 2)}\n`;
      writeFileSync(file, text, { mode: 0o600, flag: "wx" });
      exported = file;
      const files = copy.files?.length || 0;
      say(`Saved ${tilde(file, home)} (${sizeOf(Buffer.byteLength(text))}).` +
        (files ? ` It links to ${plural(files, "uploaded file")}; those links stop working when the account is deleted, so download any you want before then.` : ""));
      break;
    } catch (error) {
      say(error?.status || error?.name === "TimeoutError" ? failure(error) : `Could not write ${tilde(file, home)}: ${error.message}`, "error");
    }
  }

  // The three taps: the @handle, typed out.
  const word = preview.handle ? `@${preview.handle}` : "delete";
  const typed = await ask(`To delete ${preview.handle ? `@${preview.handle}` : "this account"}, type ${word}. Anything else keeps it.`);
  const bare = (text) => String(text || "").trim().replace(/^@/, "").toLowerCase();
  if (typed === null || bare(typed) !== bare(word)) {
    say("Kept. Nothing was deleted.");
    return { requested: false, exported, stopped: typed === null };
  }

  let schedule;
  try {
    schedule = await call(fetch, url, { method: "POST", headers: { ...headers, "Content-Type": "application/json" }, body: "{}" });
  } catch (error) {
    say(failure(error), "error");
    return { requested: false, exported };
  }
  const when = schedule.purgeAfter ? day(schedule.purgeAfter) : `${preview.graceDays} days from now`;
  say(
    `Locked. ${preview.handle ? `@${preview.handle}` : "The account"} will be deleted on ${when}.\n` +
      (schedule.mailed
        ? "To keep it, open the link we emailed you before then.\n"
        : "No email went out, so there is no link to keep it. If you change your mind, enter help at aesthetic.computer before then.\n") +
      "Signing in, hosted braincells and publishing stop working now.",
  );
  return { requested: true, exported, purgeAfter: schedule.purgeAfter };
}

// ── This computer ──

// Mirrors paths.mjs, without its lookups: those move an old Easel folder to
// its new name on the way, and a list of what to erase should move nothing.
function places({ env, home, tokenFile }) {
  const share = dataDir({ env, home });
  const oldShare = join(home, ".local", "share", "easel");
  const cache = env.XDG_CACHE_HOME || join(home, ".cache");
  // The program and what it runs on stay; erasing those is uninstalling.
  const program = new Set(["app", "node", "toolchains"]);
  const children = (dir, keep) => {
    try { return readdirSync(dir).filter(keep).map((name) => join(dir, name)); } catch { return []; }
  };
  return [
    [tokenFile, "your sign-in, shared by the AC apps on this computer"],
    [`${tokenFile}.lock`, "your sign-in's lock"],
    [env.AESEL_CONFIG_DIR, "settings and this computer's device id"],
    [join(home, ".config", "aesel"), "settings and this computer's device id"],
    [join(home, ".config", "easel"), "settings, from before the rename"],
    ...children(share, (name) => !program.has(name)).map((path) => [path, "history, transcripts and saved state"]),
    [env.AESEL_HISTORY_DIR, "saved piece versions"],
    [transcriptsDir({ env, home }), "session logs"],
    ...children(oldShare, (name) => ["history", "transcripts"].includes(name)).map((path) => [path, "history, from before the rename"]),
    [join(cache, "aesel"), "caches"],
    [join(cache, "easel"), "caches, from before the rename"],
  ];
}

function tally(path) {
  let files = 0, bytes = 0;
  const walk = (p) => {
    const stat = lstatSync(p);
    if (stat.isDirectory()) for (const name of readdirSync(p)) walk(join(p, name));
    else { files += 1; bytes += stat.size; }
  };
  try { walk(path); } catch {}
  return { files, bytes };
}

const inside = (child, parent) => {
  const rel = relative(parent, child);
  return rel === "" || (!rel.startsWith("..") && !isAbsolute(rel));
};

// Exactly what would be erased: Aesel's own folders and files that exist,
// never home itself, never anything that holds the workspace.
export function localData({ env = process.env, home = env.HOME || homedir(), cwd = process.cwd(), tokenFile = join(home, ".ac-token") } = {}) {
  const seen = new Set();
  const found = [];
  for (const [path, what] of places({ env, home, tokenFile })) {
    if (!path || seen.has(path)) continue;
    seen.add(path);
    if (inside(home, path) || inside(cwd, path) || dirname(path) === path) continue;
    let stat;
    try { stat = lstatSync(path); } catch { continue; }
    const link = stat.isSymbolicLink();
    found.push({ path, what, link, ...(link ? { files: 0, bytes: 0 } : tally(path)) });
  }
  return found;
}

export function eraseLocal(found) {
  const erased = [];
  for (const { path } of found) {
    try { rmSync(path, { recursive: true, force: true }); erased.push(path); } catch {}
  }
  return erased;
}

function listing(found, home) {
  const size = sizeOf;
  return found
    .map((f) => `  ${tilde(f.path, home)}  ${f.link ? "a link to the new folder" : `${plural(f.files, "file")}, ${size(f.bytes)}`} · ${f.what}`)
    .join("\n");
}

async function computer({ ask, say, env, home, cwd, tokenFile, eraseAt }) {
  const found = localData({ env, home, cwd, tokenFile });
  if (!found.length) {
    say("Aesel keeps nothing on this computer.");
    return { erased: [] };
  }
  const workspace = [".aesel", ".easel"].map((name) => join(cwd, name)).find((path) => existsSync(path));
  say(
    `Aesel keeps these on this computer:\n${listing(found, home)}\n` +
      "The program itself stays; uninstalling it is separate." +
      (workspace ? `\nYour projects are never touched, including ${tilde(workspace, home)}, the notes Aesel keeps beside this one.` : ""),
  );
  const answer = await ask("Erase them? Type erase to confirm. Anything else keeps them.");
  if (answer === null || answer.trim().toLowerCase() !== "erase") {
    say("Kept. Nothing on this computer was erased.");
    return { erased: [] };
  }
  if (eraseAt === "exit") {
    // A running Aesel writes its own log until it closes, so the erase
    // waits for the close, after everything else it saves.
    process.once("exit", () => {
      const erased = eraseLocal(found);
      process.stdout.write(`Erased ${plural(erased.length, "thing")} Aesel kept on this computer.\n`);
    });
    say("Aesel closes now and erases them as it goes.");
    return { erased: found.map((f) => f.path), quit: true };
  }
  const erased = eraseLocal(found);
  say(`Erased ${plural(erased.length, "thing")} Aesel kept on this computer.`);
  return { erased };
}

// The whole spell. Resolves to what happened: { requested, exported,
// purgeAfter, erased, quit }. `quit` asks the TUI to close, which erases.
export async function forgetMe({
  session, ask, say,
  fetch = session?.fetch || globalThis.fetch,
  site = session?.site || SITE,
  cwd = process.cwd(),
  env = process.env,
  home = env.HOME || homedir(),
  now = () => new Date(),
  eraseAt = "now",
} = {}) {
  const result = await account({ session, ask, say, fetch, site, cwd, home, now });
  // A slash command typed instead of an answer ends the whole spell.
  if (result.stopped) return { ...result, erased: [] };
  const local = await computer({ ask, say, env, home, cwd, tokenFile: session?.file || join(home, ".ac-token"), eraseAt });
  return { ...result, ...local };
}
