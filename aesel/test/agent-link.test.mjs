import test from "node:test";
import assert from "node:assert/strict";
import { AgentLink } from "../src/agent-link.mjs";

const status = (agents) => ({ data: JSON.stringify({ type: "agent-presence:status", content: { agents } }) });

test("the link joins the handle's room as a surface and counts its agents", () => {
  const opened = [], seen = [];
  const link = new AgentLink({ onchange: (n) => seen.push(n), connect: (url) => { const s = { url, close() { this.closed = true; } }; opened.push(s); return s; } });
  link.watch("@Jeffrey");
  assert.match(opened[0].url, /\/agent-presence\?room=jeffrey&role=surface$/);
  opened[0].onmessage(status(["claude"]));
  opened[0].onmessage(status(["claude"]));
  opened[0].onmessage(status(["claude", "coach"]));
  assert.deepEqual(seen, [1, 2]);
  link.watch("@jeffrey");
  assert.equal(opened.length, 1);
});

test("signing out, a dropped line and a name the relay refuses all clear the mark", () => {
  const opened = [], seen = [];
  const link = new AgentLink({ onchange: (n) => seen.push(n), retryMs: 3_600_000, connect: (url) => { const s = { url, close() {} }; opened.push(s); return s; } });
  link.watch("@jeffrey");
  opened[0].onmessage(status(["claude"]));
  opened[0].onclose();
  assert.deepEqual(seen, [1, 0]);
  link.watch("not signed in");
  assert.equal(link.room, null);
  assert.equal(opened.length, 1);
  link.watch("@oskie");
  opened[1].onmessage(status(["claude"]));
  link.watch(null);
  opened[1].onmessage(status(["claude"]));
  assert.deepEqual(seen, [1, 0, 1, 0]);
  link.close();
});

test("the status bar marks the handle while an agent is linked, and nobody else's line", async () => {
  const { proStatus } = await import("../src/render.mjs");
  const bar = (state) => proStatus({ model: "m", ...state }, 100, false).line;
  assert.match(bar({ account: "@jeffrey", agents: 1 }), /@jeffrey 🤖 · m/);
  assert.doesNotMatch(bar({ account: "@jeffrey", agents: 0 }), /🤖/);
  assert.doesNotMatch(bar({ account: "not signed in", agents: 1 }), /🤖/);
});
