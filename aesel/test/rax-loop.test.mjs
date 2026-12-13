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
