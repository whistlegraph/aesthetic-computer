// The `openai` backend: AcServer's loop over OpenAI's Responses API, with the
// person's own key. Fixtures only; no network.
import assert from "node:assert/strict";
import { mkdtemp, mkdir, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import test from "node:test";
import { BACKENDS, backendFor } from "../src/backends.mjs";
import { OPENAI_KEY_MISSING, openAIKey, ownKeyBackends } from "../src/open-key.mjs";
import { DEFAULT_OPENAI_MODEL } from "../src/open-models.mjs";
import { toInput, toResponsesRequest, toUsage, translateEvent, translateStream } from "../src/openai-wire.mjs";
import { pickerModels } from "../src/provider-picker.mjs";
import { validateDesktopSession } from "../src/desktop-session.mjs";

const sse = (events) => events.map((e) => `data: ${JSON.stringify(e)}\n\n`).join("");
const responseOf = (events) => new Response(sse(events), { status: 200, headers: { "Content-Type": "text/event-stream" } });

test("OpenAI translation separates cached input and preserves the reasoning subset", () => {
  assert.deepEqual(toUsage({input_tokens:90,input_tokens_details:{cached_tokens:72},
    output_tokens:25,output_tokens_details:{reasoning_tokens:17}}),
  {input_tokens:18,cache_read_input_tokens:72,output_tokens:25,output_tokens_details:{reasoning_tokens:17}});
});
async function readAll(stream) {
  const text = await new Response(stream).text();
  return text.split("\n").filter((l) => l.startsWith("data:")).map((l) => JSON.parse(l.slice(5)));
}

const callRead = (callId = "call_1", path = "README.md") => [
  { type: "response.created", response: { id: "resp_1", model: "gpt-6.2-sol" } },
  { type: "response.output_item.added", output_index: 0, item: { type: "reasoning", id: "rs_1" } },
  { type: "response.output_item.done", output_index: 0, item: { type: "reasoning", id: "rs_1", summary: [], encrypted_content: "opaque" } },
  { type: "response.output_item.added", output_index: 1, item: { type: "function_call", id: "fc_1", call_id: callId, name: "read_file", arguments: "" } },
  { type: "response.function_call_arguments.delta", output_index: 1, delta: '{"path":' },
  { type: "response.function_call_arguments.delta", output_index: 1, delta: JSON.stringify(path) + "}" },
  { type: "response.output_item.done", output_index: 1, item: { type: "function_call", id: "fc_1", call_id: callId, name: "read_file", arguments: JSON.stringify({ path }) } },
  { type: "response.completed", response: { usage: { input_tokens: 1200, input_tokens_details: { cached_tokens: 1000 }, output_tokens: 30 } } },
];
const say = (text) => [
  { type: "response.created", response: { id: "resp_2", model: "gpt-6.2-sol" } },
  { type: "response.output_item.added", output_index: 0, item: { type: "message", role: "assistant" } },
  { type: "response.output_text.delta", output_index: 0, content_index: 0, delta: text },
  { type: "response.output_item.done", output_index: 0, item: { type: "message" } },
  { type: "response.completed", response: { usage: { input_tokens: 10, output_tokens: 2 } } },
];

test("request translation: system to instructions, tools to functions, tool rounds to call items", () => {
  const body = {
    model: "gpt-6.2-sol",
    system: [{ type: "text", text: "Be brief.", cache_control: { type: "ephemeral" } }, { type: "text", text: "Workspace." }],
    messages: [
      { role: "user", content: "read it" },
      { role: "assistant", content: [{ type: "text", text: "Reading." }, { type: "tool_use", id: "call_1", name: "read_file", input: { path: "a.txt" } }] },
      { role: "user", content: [{ type: "tool_result", tool_use_id: "call_1", content: "hello" }, { type: "text", text: "diagnostic" }] },
      { role: "user", content: [{ type: "tool_result", tool_use_id: "call_2", is_error: true, content: [{ type: "text", text: "nope" }] }] },
    ],
    tools: [{ name: "read_file", description: "Read", input_schema: { type: "object", properties: { path: { type: "string" } } } }],
    max_tokens: 32000,
    thinking: { type: "enabled" },
    stream: true,
  };
  const request = toResponsesRequest(body, { maxOutputTokens: 400 });
  assert.equal(request.instructions, "Be brief.\n\nWorkspace.");
  assert.equal(request.max_output_tokens, 400);
  assert.equal(request.stream, true);
  assert.equal(request.store, false);
  assert.equal(request.thinking, undefined);
  assert.deepEqual(request.tools, [{ type: "function", name: "read_file", description: "Read", parameters: body.tools[0].input_schema, strict: false }]);
  assert.deepEqual(request.input, [
    { role: "user", content: [{ type: "input_text", text: "read it" }] },
    { role: "assistant", content: [{ type: "output_text", text: "Reading." }] },
    { type: "function_call", call_id: "call_1", name: "read_file", arguments: '{"path":"a.txt"}' },
    { type: "function_call_output", call_id: "call_1", output: "hello" },
    { role: "user", content: [{ type: "input_text", text: "diagnostic" }] },
    { type: "function_call_output", call_id: "call_2", output: "Error: nope" },
  ]);
  assert.equal(toResponsesRequest(body).max_output_tokens, 32000);
});

test("kept reasoning goes back just before the call it led to", () => {
  const reasoning = new Map([["call_1", [{ type: "reasoning", id: "rs_1", summary: [], encrypted_content: "x" }]]]);
  const input = toInput([{ role: "assistant", content: [{ type: "tool_use", id: "call_1", name: "bash", input: {} }] }], reasoning);
  assert.deepEqual(input.map((i) => i.type), ["reasoning", "function_call"]);
});

test("stream parsing: a Responses tool call becomes an Anthropic tool_use block", async () => {
  const kept = new Map();
  const events = await readAll(translateStream(responseOf(callRead()).body, kept));
  assert.deepEqual(events.map((e) => e.type), ["message_start", "content_block_start", "content_block_delta", "content_block_delta", "content_block_stop", "message_delta"]);
  assert.equal(events[0].message.model, "gpt-6.2-sol");
  assert.deepEqual(events[1].content_block, { type: "tool_use", id: "call_1", name: "read_file" });
  assert.equal(events.filter((e) => e.delta?.type === "input_json_delta").map((e) => e.delta.partial_json).join(""), '{"path":"README.md"}');
  assert.deepEqual(events.at(-1), { type: "message_delta", delta: { stop_reason: "tool_use" }, usage: { input_tokens: 200, output_tokens: 30, cache_read_input_tokens: 1000 } });
  assert.equal(kept.get("call_1")[0].encrypted_content, "opaque");
});

test("stream parsing: text, arguments sent whole, the output cap and failures", () => {
  const state = { calls: new Map(), called: false, thoughts: [], reasoning: null };
  assert.deepEqual(translateEvent({ type: "response.output_text.delta", output_index: 2, delta: "hi" }, state), [{ type: "content_block_delta", index: 2, delta: { type: "text_delta", text: "hi" } }]);
  translateEvent({ type: "response.output_item.added", output_index: 0, item: { type: "function_call", call_id: "c", name: "bash" } }, state);
  const done = translateEvent({ type: "response.output_item.done", output_index: 0, item: { type: "function_call", call_id: "c", name: "bash", arguments: '{"command":"ls"}' } }, state);
  assert.deepEqual(done.map((e) => e.type), ["content_block_delta", "content_block_stop"]);
  assert.equal(translateEvent({ type: "response.incomplete", response: { incomplete_details: { reason: "max_output_tokens" } } }, state)[0].delta.stop_reason, "max_tokens");
  assert.deepEqual(translateEvent({ type: "response.failed", response: { error: { message: "boom" } } }, state), [{ type: "error", error: { message: "boom" } }]);
});

test("the openai backend runs AcServer's loop: a tool call, its result fed back, then the answer", async (t) => {
  const previousBrowser = process.env.AESEL_BROWSER;
  process.env.AESEL_BROWSER = "off";
  t.after(() => { if (previousBrowser === undefined) delete process.env.AESEL_BROWSER; else process.env.AESEL_BROWSER = previousBrowser; });
  const dir = await mkdtemp(join(tmpdir(), "openai-wire-"));
  t.after(() => rm(dir, { recursive: true, force: true }));
  await writeFile(join(dir, "README.md"), "fixture readme\n");
  const sent = [], urls = [], auth = [];
  const replies = [responseOf(callRead()), responseOf(say("It says fixture readme."))];
  const engine = new BACKENDS.openai.Engine({ cwd: dir, pro: true, apiKey: "sk-test", jev: null,
    fetch: async (url, init) => { urls.push(url); auth.push(init.headers.Authorization); sent.push(JSON.parse(init.body)); return replies.shift(); } });
  t.after(() => engine.close());
  const seen = [];
  engine.on("notification", ({ method, params }) => seen.push({ method, params }));
  // Reads need no approval; answer any that arrive.
  engine.on("request", ({ id }) => engine.respond(id, { decision: "accept" }));
  await engine.connect();
  await engine.startTurn("What does README.md say?");
  assert.deepEqual(urls, ["https://api.openai.com/v1/responses", "https://api.openai.com/v1/responses"]);
  assert.deepEqual(auth, ["Bearer sk-test", "Bearer sk-test"]);
  assert.equal(sent[0].model, DEFAULT_OPENAI_MODEL);
  assert.ok(sent[0].tools.some((tool) => tool.name === "read_file" && tool.type === "function"));
  const second = sent[1].input;
  assert.deepEqual(second.slice(-3).map((i) => i.type), ["reasoning", "function_call", "function_call_output"]);
  assert.match(second.at(-1).output, /fixture readme/);
  const turn = seen.findLast((n) => n.method === "turn/completed").params.turn;
  assert.equal(turn.status, "completed");
  assert.equal(engine.messages.at(-1).content[0].text, "It says fixture readme.");
});

test("a refusal from OpenAI reads as the turn's error", async () => {
  const engine = new BACKENDS.openai.Engine({ apiKey: "sk-test", jev: null,
    fetch: async () => new Response(JSON.stringify({ error: { message: "Incorrect API key provided" } }), { status: 401 }) });
  let turn;
  engine.on("notification", ({ method, params }) => { if (method === "turn/completed") turn = params.turn; });
  await engine.connect();
  await engine.startTurn("hi");
  assert.equal(turn.status, "failed");
  assert.equal(turn.error.message, "Incorrect API key provided");
});

test("the backend is registered: id, alias, models, picker and desktop restore", () => {
  assert.equal(backendFor("openai").id, "openai");
  assert.equal(backendFor("gpt").id, "codex");
  assert.equal(BACKENDS.openai.command, "");
  assert.equal(BACKENDS.openai.defaultModel, DEFAULT_OPENAI_MODEL);
  assert.ok(Object.values(BACKENDS.openai.models).includes(DEFAULT_OPENAI_MODEL));
  assert.deepEqual(pickerModels({ backend: "openai", model: DEFAULT_OPENAI_MODEL }).map((m) => m.id), Object.values(BACKENDS.openai.models));
  assert.throws(() => validateDesktopSession({ schema: 1, cwd: "/elsewhere", backend: "openai" }, "/x"), /workspace mismatch/);
});

test("key resolution: env first, then openai.env, with OPENAI_ACCOUNT preferring its named key", async (t) => {
  const home = await mkdtemp(join(tmpdir(), "openai-key-"));
  t.after(() => rm(home, { recursive: true, force: true }));
  assert.equal(openAIKey({ env: {}, home }), "");
  assert.deepEqual(ownKeyBackends({ env: {}, home }), []);
  await mkdir(join(home, ".config/aesthetic-computer"), { recursive: true });
  await writeFile(join(home, ".config/aesthetic-computer/openai.env"), "OPENAI_API_KEY=file-plain\nOPENAI_API_KEY_SOSOFT=file-sosoft\n");
  assert.equal(openAIKey({ env: {}, home }), "file-plain");
  assert.equal(openAIKey({ env: { OPENAI_API_KEY: "env-plain" }, home }), "env-plain");
  assert.equal(openAIKey({ env: { OPENAI_API_KEY: "env-plain", OPENAI_ACCOUNT: "sosoft" }, home }), "file-sosoft");
  assert.equal(openAIKey({ env: { OPENAI_ACCOUNT: "sosoft", OPENAI_API_KEY_SOSOFT: "env-sosoft" }, home }), "env-sosoft");
  assert.equal(openAIKey({ env: { OPENAI_ACCOUNT: "other", OPENAI_API_KEY: "env-plain" }, home }), "env-plain");
  // Only an OpenAI key: openai is the own-key choice. Both: open stays first.
  assert.deepEqual(ownKeyBackends({ env: {}, home }), ["openai"]);
  assert.deepEqual(ownKeyBackends({ env: { OPENROUTER_API_KEY: "or" }, home }), ["open", "openai"]);
  assert.match(OPENAI_KEY_MISSING, /OPENAI_API_KEY/);
  assert.match(OPENAI_KEY_MISSING, /openai\.env/);
});

test("no key, no engine: the error names both places", async () => {
  const engine = new BACKENDS.openai.Engine({ apiKey: "", jev: null });
  await assert.rejects(engine.connect(), /OPENAI_API_KEY.*openai\.env/);
});
