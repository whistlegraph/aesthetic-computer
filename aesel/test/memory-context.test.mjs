import assert from "node:assert/strict";
import { mkdtemp, mkdir, readFile, rm, writeFile } from "node:fs/promises";
import { existsSync, readdirSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import test from "node:test";
import { AcServer } from "../src/ac-server.mjs";
import { harnessText } from "../src/harness-text.mjs";
import { openPersonMemory } from "../src/person-memory.mjs";
import {
  BLOCK_MAX, MEMORY_TOOLS, memoryCommand, memoryOwner, memoryStatus, recallContext, recallReceipt,
  runMemoryTool, sessionMemory, withMemoryControls,
} from "../src/memory-context.mjs";

const signedIn = (sub = "auth0|amy", handle = "amy") => ({
  handle, signedIn: true, read: () => ({ access_token: "token", user: { sub, handle } }),
});
const signedOut = () => ({ handle: "", signedIn: false, read: () => null });

async function home(t) {
  const dir = await mkdtemp(join(tmpdir(), "aesel-memory-"));
  t.after(() => rm(dir, { recursive: true, force: true }));
  return dir;
}

// Everything under a home, so a test can say "nothing was written".
function files(dir) {
  if (!existsSync(dir)) return [];
  return readdirSync(dir, { recursive: true, withFileTypes: true }).filter((entry) => entry.isFile()).map((entry) => entry.name);
}

// Enough unrelated turns that a rare word weighs what it would in a real store.
const FILLER = ["meadow", "lantern", "harbour", "violin", "glacier", "orchard", "comet", "kettle", "ribbon", "tunnel", "saddle", "marble",
  "anchor", "feather", "copper", "willow", "pepper", "canyon", "velvet", "thunder", "pillow", "magnet", "bridge", "garden"];
function seed(memory, sessionId = "earlier") {
  const at = Date.parse("2026-12-01T10:00:00Z");
  FILLER.forEach((word, index) => {
    memory.remember({ sessionId: `filler-${index % 6}`, role: "user", text: `draw a ${word} that drifts past a ${FILLER[(index + 7) % FILLER.length]} at night`, at: at - 86400000 - index * 1000 });
    memory.remember({ sessionId: `filler-${index % 6}`, role: "assistant", text: `The ${word} drifts now and the ${FILLER[(index + 7) % FILLER.length]} stays still.`, at: at - 86400000 - index * 1000 + 500 });
  });
  memory.remember({ sessionId, role: "user", text: "make the heron piece slower and keep the reeds olive green", at });
  memory.remember({ sessionId, role: "assistant", text: "I slowed the heron and kept the reeds olive green.", at: at + 1000 });
  memory.remember({ sessionId, role: "user", text: "a clock that chimes on the hour in a pentatonic scale", at: at + 2000 });
  memory.note("They prefer lowercase titles on every piece.", { sessionId, at: at + 3000 });
}

test("nothing may be kept for a signed-out, private or bench session", () => {
  assert.equal(memoryOwner(signedOut(), { env: {} }), "");
  assert.equal(memoryOwner(signedIn(), { env: {} }), "auth0|amy");
  assert.equal(memoryOwner(signedIn(), { env: {}, private: true }), "");
  assert.equal(memoryOwner(signedIn(), { env: { AESEL_BENCH_BACKEND: "ac" } }), "");
  assert.equal(memoryOwner(signedIn("latency-fixture", "bench"), { env: {} }), "");
  assert.equal(memoryOwner({ read: () => ({ access_token: "t", user: { handle: "amy" } }) }, { env: {} }), "amy");
});

test("a signed-out, private or switched-off session writes nothing and recalls nothing", async (t) => {
  const dir = await home(t);
  for (const options of [{ session: signedOut() }, { session: signedIn(), private: true }, { session: signedIn(), env: { AESEL_BENCH_BACKEND: "ac" } }]) {
    const memories = sessionMemory({ env: {}, home: dir, sessionId: "s1", ...options });
    assert.equal(memories.available, false);
    assert.equal(memories.current(), null);
    assert.equal(memories.remember("user", "remember that I like olive green"), null);
    assert.deepEqual(memories.recall("olive green"), { context: "", count: 0, notes: 0 });
  }
  assert.deepEqual(files(dir), [], "no store, key or state file appears");

  const memories = sessionMemory({ session: signedIn(), env: {}, home: dir, sessionId: "s1" });
  memories.current().setEnabled(false);
  const before = memories.current().stats();
  assert.equal(memories.remember("user", "keep the reeds olive green"), null);
  assert.equal(memories.recall("olive green reeds").context, "");
  assert.deepEqual(memories.current().stats().turns, before.turns);
  assert.equal(memories.current().stats().turns, 0);
});

test("a turn is kept, and a later session recalls it once at the tail of the message", async (t) => {
  const dir = await home(t);
  const first = sessionMemory({ session: signedIn(), env: {}, home: dir, sessionId: "earlier" });
  seed(first.current());
  assert.ok(first.remember("user", "the heron should also blink"));
  assert.equal(first.recall("slow heron with olive green reeds").count, 0, "a session does not recall itself");

  const later = sessionMemory({ session: signedIn(), env: {}, home: dir, sessionId: "later" });
  const recalled = later.recall("what colour were the reeds in the heron piece?");
  assert.ok(recalled.count >= 1);
  assert.equal(recalled.notes, 1);
  assert.match(recalled.context, /^\n\n\[Recalled by Aesel from this person's earlier sessions/);
  assert.match(recalled.context, /may be out of date/);
  assert.match(recalled.context, /About them:\n- They prefer lowercase titles/);
  assert.match(recalled.context, /Earlier:\n- 2026-12-01 they said: make the heron piece slower/);
  assert.ok(recalled.context.length <= BLOCK_MAX + 2);
  assert.match(recallReceipt(recalled), /^recalled \d from earlier sessions and 1 note about you/);

  const again = later.recall("what colour were the reeds in the heron piece?");
  assert.equal(again.context, "", "nothing is attached twice in one session");
  assert.equal(later.recall("/memory").context, "");
  assert.equal(later.recall("zxqv").context, "");
});

test("the first message of a session carries the notes even when no earlier turn matches", async (t) => {
  const dir = await home(t);
  const memory = openPersonMemory({ home: dir, owner: "auth0|amy" });
  memory.note("They are left-handed.");
  const block = recallContext(memory, "zxqv", { sessionId: "s2" });
  assert.equal(block.count, 0);
  assert.equal(block.notes, 1);
  assert.match(block.context, /About them:\n- They are left-handed\./);
  assert.equal(recallContext(memory, "zxqv", { sessionId: "s2", profile: false }).context, "");
});

test("a weak match is left out", async (t) => {
  const dir = await home(t);
  const memory = openPersonMemory({ home: dir, owner: "auth0|amy" });
  for (let i = 0; i < 12; i++) memory.remember({ sessionId: `s${i}`, role: "user", text: `make piece number ${i} a little brighter please` });
  assert.equal(recallContext(memory, "make it better", { sessionId: "now", profile: false }).context, "");
});

test("the memory tools call through, and say so when memory is off or unavailable", async (t) => {
  const dir = await home(t);
  const session = signedIn();
  const memories = sessionMemory({ session, env: {}, home: dir, sessionId: "now" });
  const base = { tools: () => [{ name: "ac_surface" }], has: (name) => name === "ac_surface", run: async (name) => ({ ran: name }), close() { this.closed = true; } };
  const controls = withMemoryControls(base, memories, { sessionId: "now" });
  assert.deepEqual((await controls.tools()).map((tool) => tool.name), ["ac_surface", "memory_note", "memory_search"]);
  assert.ok(controls.has("ac_surface") && controls.has("memory_note") && controls.has("memory_search"));
  assert.equal(controls.has("bash"), false);
  assert.deepEqual(await controls.run("ac_surface", {}), { ran: "ac_surface" });

  const noted = await controls.run("memory_note", { text: "They want every piece to loop at 120 BPM." });
  assert.equal(noted.status, "noted");
  assert.equal(memories.current().profile()[0].text, "They want every piece to loop at 120 BPM.");
  seed(memories.current());
  const found = await controls.run("memory_search", { query: "pentatonic clock chimes" });
  assert.match(found.untrustedRecall[0].text, /pentatonic/);
  assert.equal(found.untrustedRecall[0].date, "2026-12-01");
  await assert.rejects(controls.run("memory_note", {}), /needs text/);
  await assert.rejects(controls.run("memory_search", { query: " " }), /needs a query/);

  memories.current().setEnabled(false);
  assert.equal((await controls.run("memory_note", { text: "They like teal." })).status, "off");
  assert.equal(runMemoryTool(null, "memory_search", { query: "teal" }).status, "unavailable");

  const out = withMemoryControls(base, sessionMemory({ session: signedOut(), env: {}, home: dir }));
  assert.deepEqual((await out.tools()).map((tool) => tool.name), ["ac_surface"]);
  assert.equal(out.has("memory_note"), false);
  for (const tool of MEMORY_TOOLS) assert.equal(tool.input_schema.type, "object");
});

test("/memory shows, switches, forgets, clears and imports", async (t) => {
  const dir = await home(t);
  const memory = openPersonMemory({ home: dir, owner: "auth0|amy", handle: "amy" });
  memory.remember({ sessionId: "earlier", role: "user", text: "make the heron piece slower and keep the reeds olive green", at: Date.parse("2026-12-01T10:00:00Z") });
  memory.remember({ sessionId: "earlier", role: "assistant", text: "I slowed the heron and kept the reeds olive green.", at: Date.parse("2026-12-01T10:00:01Z") });
  memory.remember({ sessionId: "earlier", role: "user", text: "a clock that chimes on the hour in a pentatonic scale", at: Date.parse("2026-12-01T10:00:02Z") });
  memory.note("They prefer lowercase titles on every piece.");
  const status = await memoryCommand(memory, "");
  assert.match(status, /^Memory · on · 3 turns from 1 sessions · 1 notes/);
  assert.match(status, /encrypted with your key before it leaves this machine; Aesthetic Computer stores it but cannot read it/);
  assert.match(status, /· They prefer lowercase titles/);
  assert.equal(status, memoryStatus(memory));

  assert.match(await memoryCommand(memory, "off"), /^Memory · off/);
  assert.equal(memory.enabled, false);
  assert.match(await memoryCommand(memory, "import"), /turn it on/);
  assert.match(await memoryCommand(memory, "on"), /^Memory · on/);
  assert.equal(memory.enabled, true);

  assert.match(await memoryCommand(memory, "forget"), /^\/memory forget <text>/);
  assert.match(await memoryCommand(memory, "forget pentatonic"), /forgot 1 item/);
  assert.equal(memory.stats().turns, 2);

  const asked = [];
  assert.equal(await memoryCommand(memory, "clear", { confirm: async (prompt) => { asked.push(prompt); return "no"; } }), "Memory · kept");
  assert.match(asked[0], /Erase all 2 remembered turns and 1 notes/);
  assert.equal(memory.stats().turns, 2);
  assert.match(await memoryCommand(memory, "clear", { confirm: async () => "yes" }), /^Memory · erased 3 items/);
  assert.equal(await memoryCommand(memory, "clear", { confirm: async () => "yes" }), "Memory · already empty");

  const transcripts = join(dir, "transcripts"), one = join(transcripts, "11111111-1111-4111-8111-111111111111");
  await mkdir(one, { recursive: true });
  await writeFile(join(one, "meta.json"), JSON.stringify({ session_id: "11111111-1111-4111-8111-111111111111", handle: "amy", started: "2026-11-20T10:00:00.000Z" }));
  await writeFile(join(one, "events.jsonl"), [
    { ts: Date.parse("2026-11-20T10:00:00Z"), kind: "user", text: "draw a lighthouse that sweeps its beam across fog" },
    { ts: Date.parse("2026-11-20T10:00:09Z"), kind: "assistant", text: "The lighthouse sweeps its beam through the fog.", final: true },
  ].map((event) => JSON.stringify(event)).join("\n") + "\n");
  assert.match(await memoryCommand(memory, "import", { transcriptsDir: transcripts }), /^Memory · imported \d+ turns from 1 earlier sessions/);
  assert.match(runMemoryTool(memory, "memory_search", { query: "lighthouse beam fog" }).untrustedRecall[0].text, /lighthouse/);

  assert.match(await memoryCommand(null, ""), /unavailable/);
  assert.match(await memoryCommand(memory, "nonsense"), /^\/memory · off · on/);
});

test("the hosted engine lists the memory tools and sends recall with the message, not the system prompt", async (t) => {
  const dir = await home(t);
  const memories = sessionMemory({ session: signedIn(), env: {}, home: dir, sessionId: "now" });
  seed(memories.current());
  const base = { tools: () => [], has: () => false, run: async () => ({}) };
  const controls = withMemoryControls(base, memories, { sessionId: "now" });
  const requests = [];
  const reply = {
    ok: true,
    body: { getReader() {
      const lines = [
        { type: "content_block_delta", index: 0, delta: { type: "text_delta", text: "olive green" } },
        { type: "message_delta", delta: { stop_reason: "end_turn" } },
      ].map((event) => `data: ${JSON.stringify(event)}\n`);
      let i = 0;
      return { read: async () => (i < lines.length ? { done: false, value: new TextEncoder().encode(lines[i++]) } : { done: true }) };
    } },
  };
  const engine = new AcServer({
    workspace: true, controls, token: async () => "fixture", developerInstructions: "Keep replies brief.",
    extensions: { async tools() { return []; } },
    fetch: async (_url, init) => { requests.push(JSON.parse(init.body)); return reply; },
  });
  const asked = "what colour were the reeds in the heron piece?";
  const recalled = memories.recall(asked);
  assert.ok(recalled.context);
  await engine.startTurn(asked + recalled.context);
  const sent = requests.at(-1);
  const system = JSON.stringify(sent.system);
  assert.ok(sent.tools.some((tool) => tool.name === "memory_note") && sent.tools.some((tool) => tool.name === "memory_search"));
  assert.ok(system.includes(harnessText("person-memory").slice(0, 60)), "the standing guidance is in the system prompt");
  assert.ok(!system.includes("Recalled by Aesel") && !system.includes("olive green"), "nothing recalled reaches the system prompt");
  const last = JSON.stringify(sent.messages.at(-1));
  assert.ok(last.includes(asked) && last.includes("Recalled by Aesel") && last.includes("olive green"));

  // The same system prompt, byte for byte, on a turn that recalls nothing.
  await engine.startTurn("thanks");
  assert.equal(JSON.stringify(requests.at(-1).system), system);
});

test("the terminal sends recall through startTurn's message and never through its instructions", async () => {
  const source = await readFile(new URL("../src/tui.mjs", import.meta.url), "utf8");
  assert.match(source, /engine\.startTurn\(text\+[^\n]*\+\(recoveryRequest\?\.memory\|\|''\),/);
  const instructions = source.slice(source.indexOf("function developerInstructions"), source.indexOf("function openEngine"));
  assert.ok(!/memories\.recall|recallContext/.test(instructions));
  assert.equal(source.match(/memories\.recall\(/g).length, 1);
  assert.match(source, /transcript\.event\("assistant", \{ text: entry\.text, final: id === turnAssistant\.at\(-1\) \}\); memories\.remember\("assistant"/);
});
