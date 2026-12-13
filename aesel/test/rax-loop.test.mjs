import test from "node:test";
import assert from "node:assert/strict";
import { mkdtempSync, rmSync } from "node:fs";
import { join } from "node:path";
import { tmpdir } from "node:os";
import { Inbox } from "../src/inbox.mjs";
import { raxLoop } from "../src/rax-loop.mjs";

test("Rax tickets require a listening session, deduplicate and stop on account change", async t => {
  const slabHome = mkdtempSync(join(tmpdir(), "rl-"));
  const inbox = new Inbox({ slabHome, sessionId: "test" });
  await inbox.open();
  const sent = [], received = [];
  inbox.on("message", m => received.push(m));
  let user = { handle: "other", sub: "two" }, socket;
  const loop = raxLoop({
    inbox, notify() {}, session: { read: () => ({ user }), token: async () => "test" },
    connect: () => socket = { readyState: 1, send: s => sent.push(JSON.parse(s)), close() {} },
  });
  t.after(async () => { loop.close(false); await inbox.close(); rmSync(slabHome, { recursive: true }); });
  loop.start();
  assert.equal(socket, undefined);
  user = { handle: "jeffrey", sub: "one" };
  loop.start();
  const read = data => socket.onmessage({ data: JSON.stringify(data) });
  const ticket = { type: "lane:mission", id: "aa12bc34aa12bc34", task: "check the frame rate" };
  await read(ticket);
  assert.equal(received.length, 0);
  await read({ type: "lane:welcome" });
  assert.deepEqual(sent.pop(), { type: "lane:missions", token: "test" });
  await read({ type: "lane:listening", handle: "jeffrey" });
  await read({ ...ticket, task: "first\nsecond" });
  await read(ticket);
  await read(ticket);
  assert.equal(received.length, 1);
  assert.match(received[0].stamped, /rax:@jeffrey .*Rax ticket aa12bc\. check the frame rate/);
  assert.equal(received[0].urgency, "queue");
  assert.deepEqual(sent.pop(), { type: "lane:ack", id: ticket.id, ok: true });
  const old = socket;
  loop.close(true);
  loop.resume();
  assert.notEqual(socket, old);
  await read({ type: "lane:listening", handle: "jeffrey" });
  user = null;
  await read({ ...ticket, id: "ab12bc34aa12bc34" });
  assert.equal(received.length, 1);
  assert.match(loop.status(), /account changed/);
});

test("only a ticket turn drives the listener board, including retry, helpers and reconnect", async t => {
  const slabHome = mkdtempSync(join(tmpdir(), "rl-board-"));
  const inbox = new Inbox({ slabHome, sessionId: "test" });
  await inbox.open();
  const sent = [];
  let socket;
  const loop = raxLoop({
    inbox, notify() {}, session: { read: () => ({ user: { handle: "jeffrey", sub: "a" } }) },
    provider: () => "codex", machine: "local",
    connect: () => socket = { readyState: 1, send: s => sent.push(JSON.parse(s)), close() {} },
  });
  t.after(async () => { loop.close(false); await inbox.close(); rmSync(slabHome, { recursive: true }); });
  const { board } = loop;
  const snapshot = () => { board.flush(); return sent.at(-1); };
  loop.start();
  const read = data => socket.onmessage({ data: JSON.stringify(data) });
  const listening = { type: "lane:listening", handle: "jeffrey" };
  await read(listening);
  const ticket = { type: "lane:mission", id: "0123456789abcdef", task: "private request" };
  await read(ticket);
  await read(ticket);
  assert.equal(snapshot().waiting, 1);
  board.begin("unrelated");
  board.usage({ metered: true, tokens: 5000 });
  assert.deepEqual(snapshot().tickets, [{ id: "rax-" + ticket.id, status: "queued" }]);
  board.begin("rax-" + ticket.id);
  board.started();
  board.child({ id: "private-thread", agentNickname: "Nova" });
  board.worker({ type: "collabAgentToolCall", tool: "spawnAgent", receiverThreadIds: ["private-thread"] }, true);
  board.phase("approval");
  board.usage({ metered: true, tokens: 100, pricedReports: 1, usd: .05 });
  assert.deepEqual(snapshot().tickets[0], { id: "rax-" + ticket.id, agent: "codex", status: "approval", helpers: 1, names: ["Nova"], tokens: 100, usd: .05 });
  board.thread("private-thread", "idle");
  board.phase("retrying");
  board.started();
  board.usage({ metered: true, tokens: 15, unpricedReports: 1 });
  board.usage({ metered: true, tokens: 30, unpricedReports: 1 });
  await read({ ...ticket, id: "1111111111111111" });
  loop.close(true);
  loop.resume();
  await read(listening);
  assert.equal(sent.at(-1).tickets[0].tokens, 130);
  assert.equal(sent.at(-1).tickets[0].usd, undefined);
  assert.equal(sent.at(-1).tickets[0].helpers, 0);
  assert.equal(sent.at(-1).waiting, 1);
  board.dropQueue();
  board.worker({ type: "dynamicToolCall", id: "private-helper", tool: "Agent" }, false);
  assert.equal(snapshot().tickets[0].helpers, 1);
  board.finish("done");
  assert.equal(sent.at(-1).tickets[0].helpers, 0);
  assert.deepEqual(sent.at(-1).tickets.map(t => t.status), ["done", "stopped"]);
  assert.doesNotMatch(JSON.stringify(sent), /private/);
});
