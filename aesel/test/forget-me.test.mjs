import test from "node:test";
import assert from "node:assert/strict";
import { existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, statSync, symlinkSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { ACSession } from "../src/ac-session.mjs";
import { describe, dialogue, forgetMe, localData } from "../src/forget-me.mjs";

// /delete-erase-and-forget-me against a fake aesthetic.computer, in a
// throwaway home folder. Nothing here reaches the network.

const SITE = "https://aesthetic.computer";
const NOW = () => new Date("2026-12-09T12:00:00Z");
const PREVIEW = {
  handle: "me", email: "me@example.com", graceDays: 14, handleHoldDays: 90, handleGoesToSotce: false, braincells: 1200,
  counts: { paintings: 3, pieces: 1, whistlegraphs: 0, moods: 2, tapes: 0, news: 0, chat: 5, kidlispDeleted: 1, kidlispKept: 2 },
};
const EXPORT = { exportedAt: "2026-12-09T12:00:00.000Z", account: { handle: "me" }, records: { paintings: [{ code: "p1" }] }, files: [{ key: "x/p1.png" }] };

function home(t) {
  const root = mkdtempSync(join(tmpdir(), "aesel-forget-"));
  t.after(() => rmSync(root, { recursive: true, force: true }));
  const put = (path, text = "x") => { mkdirSync(dirname(join(root, path)), { recursive: true }); writeFileSync(join(root, path), text); };
  return { root, put, has: (path) => existsSync(join(root, path)) };
}

function server({ preview = { status: 200, body: PREVIEW }, post = { status: 200, body: { result: "Deleted!", state: "scheduled", purgeAfter: "2026-12-23T12:00:00.000Z", mailed: true } } } = {}) {
  const calls = [];
  const fetch = async (url, init = {}) => {
    calls.push({ url, method: init.method || "GET", auth: init.headers?.Authorization });
    const reply = init.method === "POST" ? post : url.endsWith("?export") ? { status: 200, body: EXPORT } : preview;
    return new Response(JSON.stringify(reply.body), { status: reply.status, headers: { "content-type": "application/json" } });
  };
  return { calls, fetch };
}

function signedIn(root, fetch) {
  const file = join(root, ".ac-token");
  writeFileSync(file, JSON.stringify({ access_token: "token", expires_at: Date.now() + 3_600_000, user: { sub: "auth0|me", handle: "me" } }));
  return new ACSession({ file, fetch });
}

// Answers in order; what was said, in order.
function script(answers) {
  const said = [], asked = [];
  return {
    said, asked,
    ask: async (prompt) => (asked.push(prompt), answers.length ? answers.shift() : null),
    say: (text) => said.push(text),
    text: () => said.join("\n"),
  };
}

test("it shows the preview, saves a copy, and deletes only once the @handle is typed", async (t) => {
  const { root, put } = home(t);
  put("project/main.mjs");
  const cwd = join(root, "project");
  const { calls, fetch } = server();
  const talk = script(["", "@ME", "no"]);
  const result = await forgetMe({ session: signedIn(root, fetch), ...talk, cwd, env: { HOME: root }, home: root, now: NOW });

  assert.match(talk.text(), /Deleting @me removes 3 paintings, 1 piece, 2 moods, 5 chat messages, 1 KidLisp piece, and the account itself\./);
  assert.match(talk.text(), /keeps 2 KidLisp pieces without your name/);
  assert.match(talk.text(), /You lose 1,200 braincells\./);
  assert.ok(!talk.text().includes("me@example.com"), "Aesel shows the handle, never the email");

  const file = join(cwd, "aesthetic-computer-me-2026-12-09.json");
  assert.equal(result.exported, file);
  assert.deepEqual(JSON.parse(readFileSync(file, "utf8")), EXPORT);
  assert.equal(statSync(file).mode & 0o777, 0o600, "a copy of an account is readable by its owner alone");
  assert.match(talk.text(), /links to 1 uploaded file; those links stop working/);

  assert.deepEqual(calls.map((c) => `${c.method} ${c.url.replace(SITE, "")}`), [
    "GET /api/delete-erase-and-forget-me?preview",
    "GET /api/delete-erase-and-forget-me?export",
    "POST /api/delete-erase-and-forget-me",
  ]);
  assert.ok(calls.every((c) => c.auth === "Bearer token"));
  assert.equal(result.requested, true);
  assert.match(talk.text(), /Locked\. @me will be deleted on December 23, 2026\.\nTo keep it, open the link we emailed you before then\./);
  assert.match(talk.asked[1], /type @me/);
  assert.deepEqual(result.erased, [], "this computer is a separate question, answered no");
  assert.ok(existsSync(join(root, ".ac-token")));
});

test("anything but the @handle keeps the account", async (t) => {
  const { root } = home(t);
  for (const answer of ["@them", "yes", "delete", ""]) {
    const { calls, fetch } = server();
    const talk = script(["no", answer, "no"]);
    const result = await forgetMe({ session: signedIn(root, fetch), ...talk, cwd: root, env: { HOME: root }, home: root, now: NOW });
    assert.equal(result.requested, false, answer);
    assert.ok(!calls.some((c) => c.method === "POST"), answer);
    assert.match(talk.text(), /Kept\. Nothing was deleted\./);
  }
});

test("a copy never overwrites a file, and a slash command instead of an answer ends the spell", async (t) => {
  const { root, put } = home(t);
  put("project/mine.json", "my own file");
  const cwd = join(root, "project");
  const { calls, fetch } = server();
  const talk = script(["mine.json", null]);
  const result = await forgetMe({ session: signedIn(root, fetch), ...talk, cwd, env: { HOME: root }, home: root, now: NOW });
  assert.equal(readFileSync(join(cwd, "mine.json"), "utf8"), "my own file");
  assert.match(talk.text(), /~\/project\/mine\.json already exists/);
  assert.equal(result.stopped, true);
  assert.ok(!calls.some((c) => c.method === "POST"));
  assert.equal(talk.asked.length, 2, "nothing more is asked once they move on");
});

test("a locked or signed-out account is explained, and this computer can still be erased", async (t) => {
  const { root } = home(t);
  const { fetch } = server({ preview: { status: 401, body: { message: "Authorization failure..." } } });
  const talk = script(["no"]);
  await forgetMe({ session: signedIn(root, fetch), ...talk, cwd: root, env: { HOME: root }, home: root, now: NOW });
  assert.match(talk.text(), /did not accept this sign-in\. If you already asked to delete the account, it is locked/);
  assert.match(talk.asked[0], /Erase them\?/);

  const outside = script(["no"]);
  let reached = false;
  const session = new ACSession({ file: join(root, "nobody", ".ac-token"), fetch: async () => { reached = true; } });
  await forgetMe({ session, ...outside, cwd: root, env: { HOME: root }, home: root, now: NOW });
  assert.equal(reached, false, "signed out, nothing goes over the network");
  assert.match(outside.text(), /Not signed in, so only this computer's Aesel data can be erased here/);
});

// A home folder the way an installed, used Aesel leaves it.
function used({ put, root }) {
  put(".ac-token", JSON.stringify({ user: {} }));
  put(".config/aesel/device-id", "device");
  put(".config/aesel/provider.json", "{}");
  symlinkSync(join(root, ".config/aesel"), join(root, ".config/easel"));
  put(".local/share/aesel/history/piece/v1.mjs");
  put(".local/share/aesel/transcripts/s1/events.jsonl");
  put(".local/share/aesel/journal/j1.easel");
  put(".local/share/aesel/masthead.json", "{}");
  put(".local/share/aesel/app/bin/aesel", "program");
  put(".local/share/aesel/node/bin/node", "runtime");
  put(".local/share/aesel/toolchains/gbdk/lcc", "toolchain");
  put(".local/share/easel/bin/easel", "old program");
  put(".local/share/easel/history/old.mjs");
  put(".cache/aesel/appearance/x.json");
  put("project/main.mjs", "my piece");
  put("project/.aesel/session.json", "{}");
}

test("signed out, it lists exactly what Aesel keeps here, erases only that, and never a project or the program", async (t) => {
  const h = home(t);
  used(h);
  const cwd = join(h.root, "project");
  const talk = script(["erase"]);
  const session = new ACSession({ file: join(h.root, ".ac-token"), fetch: async () => { throw new Error("offline"); } });
  const result = await forgetMe({ session, ...talk, cwd, env: { HOME: h.root }, home: h.root, now: NOW });

  const listed = talk.said.find((line) => line.startsWith("Aesel keeps these"));
  for (const path of ["~/.ac-token", "~/.config/aesel", "~/.config/easel", "~/.local/share/aesel/history", "~/.local/share/aesel/transcripts", "~/.local/share/aesel/journal", "~/.local/share/aesel/masthead.json", "~/.local/share/easel/history", "~/.cache/aesel"]) {
    assert.ok(listed.includes(`  ${path}  `), `${path} is listed`);
    assert.equal(h.has(path.slice(2)), false, `${path} is erased`);
  }
  assert.match(listed, /~\/\.config\/easel {2}a link to the new folder/);
  assert.match(listed, /~\/project\/\.aesel, the notes Aesel keeps beside this one/);
  assert.equal(result.erased.length, 9);
  for (const kept of [".local/share/aesel/app/bin/aesel", ".local/share/aesel/node/bin/node", ".local/share/aesel/toolchains/gbdk/lcc", ".local/share/easel/bin/easel", "project/main.mjs", "project/.aesel/session.json"]) {
    assert.ok(h.has(kept), `${kept} stays`);
  }
  for (const program of ["app", "node", "toolchains"]) assert.ok(!listed.includes(`aesel/${program}`));
});

test("no answer but erase erases anything, and inside a running Aesel the erase waits for it to close", async (t) => {
  const h = home(t);
  used(h);
  const cwd = join(h.root, "project");
  const signedOut = () => new ACSession({ file: join(h.root, "none"), fetch: async () => {} });
  const kept = script(["yes"]);
  assert.deepEqual((await forgetMe({ session: signedOut(), ...kept, cwd, env: { HOME: h.root }, home: h.root })).erased, []);
  assert.ok(h.has(".config/aesel/device-id"));

  const before = new Set(process.listeners("exit"));
  const later = script(["ERASE"]);
  const result = await forgetMe({ session: signedOut(), ...later, cwd, env: { HOME: h.root }, home: h.root, eraseAt: "exit" });
  const [onExit] = process.listeners("exit").filter((listener) => !before.has(listener));
  process.removeListener("exit", onExit);
  assert.equal(result.quit, true);
  assert.ok(h.has(".config/aesel/device-id"), "nothing is erased while Aesel is still open");
  assert.match(later.text(), /Aesel closes now and erases them as it goes\./);
  const write = process.stdout.write;
  let printed = "";
  process.stdout.write = (text) => { printed += text; return true; };
  try { onExit(); } finally { process.stdout.write = write; }
  assert.ok(!h.has(".config/aesel/device-id"));
  assert.ok(h.has("project/main.mjs"));
  assert.match(printed, /Erased 8 things Aesel kept on this computer\./);
});

test("a folder that holds the workspace or home is never on the list", (t) => {
  const h = home(t);
  used(h);
  const env = { HOME: h.root, AESEL_CONFIG_DIR: h.root, AESEL_HISTORY_DIR: join(h.root, "project") };
  const paths = localData({ env, home: h.root, cwd: join(h.root, "project") }).map((f) => f.path);
  assert.ok(!paths.includes(h.root));
  assert.ok(!paths.includes(join(h.root, "project")));
  assert.ok(paths.includes(join(h.root, ".config", "aesel")));
});

test("in the TUI, the next line typed answers the question; a slash command drops it", async () => {
  const shown = [];
  const talk = dialogue((text, kind) => shown.push([kind, text]));
  const first = talk.ask("Erase them?");
  assert.equal(talk.waiting, true);
  assert.equal(talk.answer("/help"), false, "the command runs as typed");
  assert.equal(await first, null);
  assert.equal(talk.waiting, false);
  const second = talk.ask("Erase them?");
  assert.equal(talk.answer("erase"), true);
  assert.equal(await second, "erase");
  assert.equal(talk.answer("stray"), false, "with no question open, a line is just a line");
  assert.deepEqual(shown, [["notice", "Erase them?"], ["notice", "Erase them?"], ["notice", "› erase"]], "never a user message, which a shared transcript would upload");
});

test("counts this version does not know are still shown", () => {
  assert.match(describe({ ...PREVIEW, counts: { paintings: 1, devices: 2, sketches: 4 } }), /1 painting, 2 registered devices, sketches 4, and the account itself/);
  assert.match(describe({ ...PREVIEW, handleGoesToSotce: true }), /@me stays with your Sotce Net account\./);
});
