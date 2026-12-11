import test from "node:test";
import assert from "node:assert/strict";
import { AcServer } from "../src/ac-server.mjs";
import { completedWorkspaceHandoff } from "../src/workspace-handoff.mjs";

const user = content => ({role: "user", content});
const reply = text => ({role: "assistant", content: [{type: "text", text}]});
function round(name, id, input, content, is_error = false) {
  return [
    {role: "assistant", content: [{type: "tool_use", name, id, input}]},
    user([{type: "tool_result", tool_use_id: id, content, ...(is_error && {is_error})}]),
  ];
}
const evidence = "head\n" + "x".repeat(12000) + "fps=54.2" + "y".repeat(12000) + "\n[exit 0]";
const inspection = () => [
  user("Inspect the client, keep the current branch."),
  ...round("ac_surface", "surface", {action: "inspect"}, '{"renderer":"webgpu","source":"client"}'),
  ...round("bash", "profile", {command: "profile-client"}, evidence),
  ...round("read_file", "source", {path: "renderer.mjs"}, "r".repeat(24000)),
  ...round("search", "references", {pattern: "frameTime"}, "s".repeat(24000)),
  ...round("edit_file", "edit", {path: "renderer.mjs"}, "Edited renderer.mjs."),
  ...round("bash", "revision", {command: "git rev-parse HEAD"}, "bd152e8\n[exit 0]"),
  ...round("read_file", "failed", {path: "old.log"}, "Permission denied", true),
  reply("Patched renderer.mjs. Preview verification pending."),
];

test("only completed, sufficiently bulky discovery crosses a handoff boundary", () => {
  const finished = inspection();
  assert.deepEqual(completedWorkspaceHandoff(finished.slice(0, -1)), []);
  const small = [user("look"), ...round("bash", "short", {}, "ok"), reply("ready")];
  assert.deepEqual(completedWorkspaceHandoff(small), []);
  const packed = completedWorkspaceHandoff(finished);
  assert.equal(packed.length, finished.length);
  assert.ok(JSON.stringify(packed).length < JSON.stringify(finished).length / 10);
  for (const [i, message] of finished.entries()) {
    const id = message.content?.[0]?.tool_use_id;
    if (!["profile", "source", "references"].includes(id)) assert.deepEqual(packed[i], message);
  }
  assert.deepEqual(completedWorkspaceHandoff([...finished, ...small]), packed);
  const interrupted = [user("earlier"), ...round("bash", "incomplete", {}, evidence)];
  assert.deepEqual(completedWorkspaceHandoff([...interrupted, ...finished]).slice(0, interrupted.length), interrupted);
});

test("a follow-up retrieves an original observation by ID without rerunning a command", async () => {
  const calls = [];
  const engine = new AcServer({workspace: true, token: () => "fixture", fetch: async (_url, init) => {
    calls.push(JSON.parse(init.body));
    const events = calls.length === 1 ? [
      {type: "content_block_start", index: 0, content_block: {type: "tool_use", id: "lookup", name: "read_tool_result"}},
      {type: "content_block_delta", index: 0, delta: {type: "input_json_delta", partial_json: '{"id":"profile","find":"fps="}'}},
      {type: "content_block_stop", index: 0},
      {type: "message_delta", delta: {stop_reason: "tool_use"}},
    ] : [
      {type: "content_block_delta", index: 0, delta: {type: "text_delta", text: "54.2 fps"}},
      {type: "message_delta", delta: {stop_reason: "end_turn"}},
    ];
    return new Response(events.map(e => "data: " + JSON.stringify(e) + "\n\n").join(""));
  }});
  engine.messages = inspection();
  const ask = "What did the client profile measure?";
  await engine.startTurn(ask);
  assert.equal(calls.length, 2);
  const [first, second] = calls;
  assert.ok(first.tools.some(t => t.name === "read_tool_result"));
  assert.equal(first.messages.at(-1).content, ask);
  assert.doesNotMatch(JSON.stringify(first.messages), /fps=54.2/);
  assert.deepEqual(second.messages.slice(0, first.messages.length), first.messages);
  const observed = JSON.parse(second.messages.at(-1).content[0].content);
  assert.match(observed.text, /^fps=54.2/);
  assert.equal(observed.id, "profile");
  assert.equal(engine.messages[4].content[0].content, evidence);
  await engine.newThread();
  await engine.startTurn("hello");
  assert.ok(!calls.at(-1).tools.some(t => t.name === "read_tool_result"));
});
