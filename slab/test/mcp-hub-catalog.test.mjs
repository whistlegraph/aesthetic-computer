import test from "node:test";
import assert from "node:assert/strict";
import { discovery } from "../bin/mcp-hub.mjs";

const entry = {
  hello: { protocolVersion: "2024-11-05", capabilities: { tools: {} }, serverInfo: { name: "fixture", version: "1" } },
  tools: [{ name: "example", inputSchema: { type: "object" } }],
};

test("catalog keeps fixed protocol versions and negotiates echo servers per client", () => {
  const hello = { method: "initialize", id: 0, params: { protocolVersion: "2025-06-18" } };
  const echo = { ...entry, echoVersion: true };
  assert.equal(discovery(echo, hello).result.protocolVersion, "2025-06-18");
  assert.equal(discovery(entry, hello).result.protocolVersion, "2024-11-05");
  assert.equal(discovery(echo, { ...hello, params: {} }).result.protocolVersion, "2024-11-05");
});

test("discovery handles notifications and preserves client IDs without a worker", () => {
  assert.equal(discovery(entry, { method: "notifications/initialized" }), null);
  for (const id of [0, "client"]) {
    assert.deepEqual(discovery(entry, { method: "tools/list", id }), {
      jsonrpc: "2.0", id, result: { tools: entry.tools },
    });
    assert.deepEqual(discovery(entry, { method: "ping", id }).result, {});
  }
});

test("status lookup never wakes a tools-only server", () => {
  assert.equal(discovery(entry, { method: "server/discover", id: 0 }).error.code, -32601);
  for (const [method, field] of [["resources/list", "resources"], ["resources/templates/list", "resourceTemplates"], ["prompts/list", "prompts"]]) {
    assert.deepEqual(discovery(entry, { method, id: 1 }).result, { [field]: [] });
    const full = { ...entry, hello: { capabilities: { resources: {}, prompts: {} } } };
    assert.equal(discovery(full, { method, id: 1 }), undefined);
  }
});

test("calls, uncached servers and paginated requests go to a live worker", () => {
  assert.equal(discovery(undefined, { method: "initialize", id: 1 }), undefined);
  assert.equal(discovery(entry, { method: "tools/list", id: 1, params: { cursor: "next" } }), undefined);
  assert.equal(discovery(entry, { method: "tools/call", id: 1, params: { name: "example" } }), undefined);
  assert.equal(discovery(entry, { method: "notifications/cancelled" }), undefined);
});
