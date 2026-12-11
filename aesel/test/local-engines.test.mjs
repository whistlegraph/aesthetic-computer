import test from "node:test";
import assert from "node:assert/strict";
import { chmodSync, mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { findEngines, onPath } from "../src/local-engines.mjs";
import { gateLook, requireAccountEntry } from "../src/account-entry.mjs";

// No model server answers on this computer.
const offline = async () => { throw new Error("connection refused"); };

// A computer with nothing on it, and helpers to put things there.
function computer() {
  const home = mkdtempSync(join(tmpdir(), "aesel-engines-"));
  const bin = join(home, "bin");
  mkdirSync(bin);
  const install = name => { writeFileSync(join(bin, name), "#!/bin/sh\n"); chmodSync(join(bin, name), 0o755); };
  const put = (file, text = "{}") => { mkdirSync(join(home, file, ".."), { recursive: true }); writeFileSync(join(home, file), text); };
  return { home, env: { PATH: bin }, install, put, done: () => rmSync(home, { recursive: true, force: true }) };
}

test("an engine counts only when it is installed and signed in, or its key is here", async () => {
  const c = computer();
  try {
    const none = async () => false;
    assert.deepEqual(await findEngines({ env: c.env, home: c.home, platform: "linux", keychain: none, fetch: offline }), []);
    c.install("claude");
    assert.deepEqual(await findEngines({ env: c.env, home: c.home, platform: "linux", keychain: none, fetch: offline }), [], "installed but signed out");
    c.put(".claude/.credentials.json");
    c.install("codex");
    c.put(".codex/auth.json");
    c.put(".config/aesthetic-computer/openrouter.env", "OPENROUTER_API_KEY=sk-or-test\n");
    const found = await findEngines({ env: c.env, home: c.home, platform: "linux", keychain: none, fetch: offline });
    assert.deepEqual(found.map(e => [e.id, e.how]), [["claude", "signed in here"], ["codex", "signed in here"], ["open", "key found"]]);
    assert.ok(found.every(e => !JSON.stringify(e).includes("sk-or-test")), "the key itself is never carried");
  } finally { c.done(); }
});

test("on a Mac, Claude's sign-in is the keychain entry, asked about by name only", async () => {
  const c = computer();
  try {
    c.install("claude");
    const asked = [];
    const found = await findEngines({ env: c.env, home: c.home, platform: "darwin", keychain: async name => { asked.push(name); return true; }, fetch: offline });
    assert.deepEqual(asked, ["Claude Code-credentials"]);
    assert.deepEqual(found.map(e => e.id), ["claude"]);
    assert.equal(onPath("claude", { env: c.env }), true);
    assert.equal(onPath("claude", { env: { PATH: "" } }), false);
  } finally { c.done(); }
});

test("the door offers the engines it found, and a number goes on without an account", async () => {
  const look = gateLook();
  const table = look.explain("sign-in", null, [{ id: "claude", name: "Claude", how: "signed in here" }, { id: "open", name: "OpenRouter", how: "key found" }]);
  assert.match(table, /Enter {2}Aesthetic\.Computer {2}sign in · a free daily allowance/);
  assert.match(table, /1 {6}🦀 Claude {11}signed in here · your plan pays/);
  assert.match(table, /2 {6}🔀 OpenRouter {7}key found · your key pays/);
  assert.match(look.explain("sign-in", null, []), /Or bring your own engine/);

  const session = { async requireAccount() { throw new Error("Not signed in"); }, async login() { assert.fail("no sign-in"); } };
  let written = "";
  const entry = await requireAccountEntry(session, {
    output: { write(text) { written += text; } },
    question: async () => "2",
    env: { AESEL_GREETED: "1" },
    engines: Promise.resolve([{ id: "claude", name: "Claude", how: "signed in here" }, { id: "open", name: "OpenRouter", how: "key found" }]),
  });
  assert.deepEqual(entry, { backend: "open" });
  assert.match(written, /Opening Aesel on OpenRouter, no account needed\./);
});

test("a number past the list, or in the handle step, is not an engine", async () => {
  const prompts = [];
  let calls = 0;
  const session = { async requireAccount() { if (calls++ < 1) throw new Error("Not signed in"); }, async login() {} };
  const entry = await requireAccountEntry(session, {
    output: { write() {} }, env: { AESEL_GREETED: "1" },
    question: async prompt => { prompts.push(prompt); return prompts.length === 1 ? "7" : ""; },
    engines: [{ id: "codex", name: "Codex", how: "signed in here" }],
  });
  assert.equal(entry, true, "7 was not an engine, so the door stayed; Enter then signed in");
});

test("out of braincells, the pause shows when the allowance comes back and the ways on", async () => {
  const { allowanceReset, cleanText, headerAction, renderFrame } = await import("../src/render.mjs");
  assert.equal(allowanceReset(Date.UTC(2026, 11, 9, 18, 48)), "5 h 12 m");
  assert.equal(allowanceReset(Date.UTC(2026, 11, 9, 23, 59, 30)), "1 m");
  const state = {
    entries: [{ kind: "user", text: "a bouncing ball" }], input: "", modelLabel: "m", workspace: "/tmp", busy: true,
    status: "waiting for braincells", walletPausedAt: Date.now() - 1000, nowMs: Date.UTC(2026, 11, 9, 18, 48),
    walletChoices: ["buy more braincells", "go on with Claude, your plan pays"],
  };
  const screen = cleanText(renderFrame(state, 100, 30, false));
  assert.match(screen, /OUT OF BRAINCELLS/);
  assert.match(screen, /comes back in 5 h 12 m \(midnight UTC\)/);
  const one = screen.split("\n").find(row => row.includes("1  buy more braincells"));
  const two = screen.split("\n").find(row => row.includes("2  go on with Claude, your plan pays"));
  assert.ok(one && two);
  assert.equal(one.indexOf("1"), two.indexOf("2"), "the ways on line up as one block");
  const short = cleanText(renderFrame({ ...state, walletChoices: [] }, 100, 30, false));
  assert.match(short, /Click to top up/);
  for (const label of ["OUT OF BRAINCELLS", "1  buy more braincells", "Click to top up"]) {
    const rows = screen.split("\n");
    const row = rows.findIndex(line => line.includes(label));
    assert.equal(headerAction(state, 100, 30, rows[row].indexOf(label) + 1, row + 1), "braincells");
  }
});

test("a model server running here with a model loaded is an engine, free and private; one with none is not", async () => {
  const c = computer();
  try {
    const asked = [];
    const fetch = async (url) => {
      asked.push(url);
      if (url.startsWith("http://127.0.0.1:11434/")) return new Response(JSON.stringify({ data: [{ id: "qwen3:8b" }] }));
      if (url.startsWith("http://127.0.0.1:1234/")) return new Response(JSON.stringify({ data: [] }));
      throw new Error("connection refused");
    };
    const found = await findEngines({ env: c.env, home: c.home, platform: "linux", keychain: async () => false, fetch });
    assert.deepEqual(found, [{ id: "ollama", name: "Ollama", how: "running here", pays: "free, on this computer" }]);
    assert.ok(asked.every((url) => url.endsWith("/v1/models")), "it only asks what each server has");
    const door = gateLook().explain("signin", null, found);
    assert.match(door, /Ollama\s+running here · free, on this computer/);
  } finally { c.done(); }
});
