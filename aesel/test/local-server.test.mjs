// A model on this computer: Aesel's own loop against a server that answers
// the Anthropic Messages API on localhost, the way Ollama, LM Studio and
// llama-server do.
import test from "node:test";
import assert from "node:assert/strict";
import { createServer } from "node:http";
import { BACKENDS, backendFor } from "../src/backends.mjs";
import { localBase, localModels } from "../src/local-models.mjs";
import { localEngine } from "../src/local-server.mjs";
import { pickerModels } from "../src/provider-picker.mjs";

// A stand-in for Ollama: two models, and a streamed reply that says hello.
async function ollama() {
  const seen = [];
  const server = createServer((request, response) => {
    let body = "";
    request.on("data", (chunk) => { body += chunk; });
    request.on("end", () => {
      seen.push({ url: request.url, body: body && JSON.parse(body), auth: request.headers.authorization });
      if (request.url === "/v1/models") return response.end(JSON.stringify({ object: "list", data: [{ id: "qwen3:8b" }, { id: "gemma3:4b" }] }));
      if (request.url !== "/v1/messages") { response.statusCode = 404; return response.end(); }
      response.setHeader("Content-Type", "text/event-stream");
      for (const event of [
        { type: "message_start", message: { id: "m", role: "assistant", content: [], usage: { input_tokens: 10, output_tokens: 0 } } },
        { type: "content_block_start", index: 0, content_block: { type: "text", text: "" } },
        { type: "content_block_delta", index: 0, delta: { type: "text_delta", text: "hello from " } },
        { type: "content_block_delta", index: 0, delta: { type: "text_delta", text: "this computer" } },
        { type: "content_block_stop", index: 0 },
        { type: "message_delta", delta: { stop_reason: "end_turn" }, usage: { output_tokens: 4 } },
        { type: "message_stop" },
      ]) response.write(`event: ${event.type}\ndata: ${JSON.stringify(event)}\n\n`);
      response.end();
    });
  });
  await new Promise((resolve) => server.listen(0, "127.0.0.1", resolve));
  return { url: `http://127.0.0.1:${server.address().port}`, seen, close: () => new Promise((resolve) => server.close(resolve)) };
}

test("where each server answers: its own variable, Ollama's OLLAMA_HOST, or its usual port", () => {
  assert.equal(localBase("ollama", {}), "http://127.0.0.1:11434");
  assert.equal(localBase("ollama", { OLLAMA_HOST: "0.0.0.0:11500" }), "http://127.0.0.1:11500", "the address it listens on is called on localhost");
  assert.equal(localBase("ollama", { OLLAMA_HOST: "box.local:11434", AESEL_OLLAMA_URL: "http://other:1/v1/" }), "http://other:1");
  assert.equal(localBase("lmstudio", {}), "http://127.0.0.1:1234");
  assert.equal(localBase("llamacpp", {}), "http://127.0.0.1:8080");
  assert.equal(backendFor("llama.cpp").id, "llamacpp");
  assert.ok(["ollama", "lmstudio", "llamacpp"].every((id) => BACKENDS[id].local && !BACKENDS[id].command), "nothing to install for Aesel's side");
});

test("a local server's models are exactly what it has, with no default row to fall back on", () => {
  const catalog = [{ model: "qwen3:8b", displayName: "qwen3:8b" }];
  assert.deepEqual(pickerModels({ backend: "ollama", model: "", catalog }).map((row) => row.id), ["qwen3:8b"]);
  assert.deepEqual(pickerModels({ backend: "ollama", model: "gone:1b", catalog }).map((row) => row.id), ["gone:1b", "qwen3:8b"], "a remembered model that is gone still shows");
});

test("Aesel's loop runs on a local server: its first model when none is named, streamed, with no key", async (t) => {
  const fake = await ollama();
  const before = process.env.AESEL_OLLAMA_URL;
  process.env.AESEL_OLLAMA_URL = fake.url;
  t.after(async () => { if (before === undefined) delete process.env.AESEL_OLLAMA_URL; else process.env.AESEL_OLLAMA_URL = before; await fake.close(); });
  assert.deepEqual((await localModels("ollama")).map((row) => row.model), ["qwen3:8b", "gemma3:4b"]);
  const Engine = await localEngine("ollama");
  const engine = new Engine({});
  const deltas = [];
  let completed = null;
  engine.on("notification", ({ method, params }) => {
    if (method === "item/agentMessage/delta") deltas.push(params.delta);
    if (method === "item/completed" && params.item?.text) completed = params.item;
  });
  await engine.connect();
  await engine.startTurn("hi");
  assert.equal(deltas.join(""), "hello from this computer");
  assert.equal(completed.text, "hello from this computer");
  const asked = fake.seen.find((request) => request.url === "/v1/messages");
  assert.equal(asked.body.model, "qwen3:8b", "the first model the server lists");
  assert.equal(asked.body.stream, true);
  assert.equal(asked.auth, "Bearer local", "no real key goes anywhere");
  const named = new Engine({ model: "gemma3:4b" });
  assert.equal(named.model, "gemma3:4b");
});

test("a local server with nothing pulled says what to do", async () => {
  const { LocalServer } = await import("../src/local-server.mjs");
  assert.throws(() => new LocalServer({ server: "ollama", model: "" }), /pull one/);
});
