import test from "node:test";
import assert from "node:assert/strict";
import { toolFacts } from "../src/tool-facts.mjs";

test("a command records its exit code, duration and output size", () => {
  assert.deepEqual(toolFacts({ exitCode: 2, durationMs: 41.6, aggregatedOutput: "héllo" }), { exitCode: 2, durationMs: 42, outputBytes: 6 });
});

test("duration falls back to the time since the call began", () => {
  assert.deepEqual(toolFacts({ result: { content: [{ type: "text", text: "ok" }] } }, 1000, 1250), { durationMs: 250, outputBytes: 2 });
});

test("an item with nothing to measure adds nothing", () => {
  assert.deepEqual(toolFacts({}), {});
});
