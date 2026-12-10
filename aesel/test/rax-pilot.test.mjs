// 🛸 The RAX cockpit's pilot (src/rax-pilot.mjs): tools to lane calls, a
// streamed turn with a tool call, and history cut at a person's words.
import assert from "node:assert/strict";
import test from "node:test";
import { laneCall, pilotTurn, keepHistory, PILOT_TOOLS } from "../src/rax-pilot.mjs";

const stream = (events) => new Response(new ReadableStream({
  start(c) { for (const e of events) c.enqueue(new TextEncoder().encode(`data: ${JSON.stringify(e)}\n\n`)); c.close(); },
}), { status: 200, headers: { "content-type": "text/event-stream" } });

test("every tool is one of the lane's calls, with its arguments in shape", () => {
  for (const tool of PILOT_TOOLS) assert.ok(laneCall(tool.name, { target: "x", text: "hi", seconds: 1 }), tool.name);
  assert.deepEqual(laneCall("rax_walk_to", { target: "trampoline" }), { verb: "walkTo", args: ["trampoline", { within: 1.5, seconds: 30 }] });
  assert.deepEqual(laneCall("rax_walk_to", { x: 3, z: -4, within: 1 }), { verb: "walkTo", args: [{ x: 3, z: -4 }, { within: 1, seconds: 30 }] });
  assert.equal(laneCall("rax_walk_to", {}), null);
  assert.deepEqual(laneCall("rax_move", { fwd: 1, seconds: 99 }), { verb: "move", args: [{ fwd: 1, right: 0, seconds: 20 }] });
  assert.equal(laneCall("rax_say", { text: "  " }), null);
  assert.equal(laneCall("rax_eval", {}), null);
});

test("a turn calls the lane for each tool use and reports in a line", async () => {
  const bodies = [], calls = [], events = [];
  const replies = [
    stream([
      { type: "content_block_start", index: 0, content_block: { type: "tool_use", id: "t1", name: "rax_walk_to" } },
      { type: "content_block_delta", index: 0, delta: { type: "input_json_delta", partial_json: '{"targ' } },
      { type: "content_block_delta", index: 0, delta: { type: "input_json_delta", partial_json: 'et":"trampoline"}' } },
      { type: "content_block_stop", index: 0 },
      { type: "message_delta", delta: { stop_reason: "tool_use" } },
    ]),
    stream([
      { type: "content_block_start", index: 0, content_block: { type: "text", text: "" } },
      { type: "content_block_delta", index: 0, delta: { type: "text_delta", text: "On the trampoline, " } },
      { type: "content_block_delta", index: 0, delta: { type: "text_delta", text: "nobody near." } },
      { type: "message_delta", delta: { stop_reason: "end_turn" } },
    ]),
  ];
  const fetchImpl = async (url, init) => { bodies.push({ url, headers: init.headers, body: JSON.parse(init.body) }); return replies.shift(); };
  const call = async (verb, ...args) => { calls.push([verb, ...args]); return { ok: true, arrived: true }; };
  const { text, history } = await pilotTurn({ ask: "go to the trampoline", call, token: async () => "tok", site: "https://ac.test", model: "m", fetchImpl, onEvent: (e) => events.push(e.kind) });
  assert.equal(text, "On the trampoline, nobody near.");
  assert.deepEqual(calls, [["walkTo", "trampoline", { within: 1.5, seconds: 30 }]]);
  assert.equal(bodies[0].url, "https://ac.test/api/easel-inference");
  assert.equal(bodies[0].headers.Authorization, "Bearer tok");
  assert.equal(bodies[0].headers["x-ac-client"], "aesel-rax");
  assert.equal(bodies[0].body.tools.length, PILOT_TOOLS.length);
  assert.deepEqual(bodies[1].body.messages.at(-1).content[0], { type: "tool_result", tool_use_id: "t1", content: '{"ok":true,"arrived":true}' });
  assert.deepEqual(events.filter((e) => e !== "text"), ["tool", "result"]);
  assert.equal(history[0].content, "go to the trampoline");
});

test("a refusal from the wallet is said plainly, and no token means no call", async () => {
  const fetchImpl = async () => new Response(JSON.stringify({ error: { message: "Out of braincells" } }), { status: 402 });
  await assert.rejects(pilotTurn({ ask: "jump", call: async () => ({}), token: "t", fetchImpl }), /Out of braincells/);
  await assert.rejects(pilotTurn({ ask: "jump", call: async () => ({}), token: async () => null, fetchImpl }), /not signed in/);
});

test("history keeps the last exchanges, starting at a person's words", () => {
  const turn = (n) => [
    { role: "user", content: `ask ${n}` },
    { role: "assistant", content: [{ type: "tool_use", id: `t${n}`, name: "rax_jump", input: {} }] },
    { role: "user", content: [{ type: "tool_result", tool_use_id: `t${n}`, content: "{}" }] },
    { role: "assistant", content: [{ type: "text", text: `done ${n}` }] },
  ];
  const all = [1, 2, 3, 4, 5].flatMap(turn);
  const kept = keepHistory(all, 10);
  assert.equal(kept[0].content, "ask 4");
  assert.equal(kept.length, 8);
});

test("rax_perf is a lane call, in milliseconds and kept to ten seconds", async () => {
  const { laneCall, PILOT_TOOLS } = await import("../src/rax-pilot.mjs");
  const { RAX_VERBS } = await import("../src/rax-link.mjs");
  assert.ok(PILOT_TOOLS.some((t) => t.name === "rax_perf"));
  assert.ok(RAX_VERBS.includes("perf"));
  assert.deepEqual(laneCall("rax_perf", {}), { verb: "perf", args: [{ ms: 0 }] });
  assert.deepEqual(laneCall("rax_perf", { seconds: 4 }), { verb: "perf", args: [{ ms: 4000 }] });
  assert.deepEqual(laneCall("rax_perf", { seconds: 600 }), { verb: "perf", args: [{ ms: 10000 }] });
});
