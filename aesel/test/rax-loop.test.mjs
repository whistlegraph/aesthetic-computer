import test from "node:test";
import assert from "node:assert/strict";
import { mkdtempSync, rmSync } from "node:fs";
import { join } from "node:path";
import { tmpdir } from "node:os";
import { Inbox } from "../src/inbox.mjs";
import { raxLoop, ticketPrompt, ticketTask } from "../src/rax-loop.mjs";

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

test("queued tickets share one prompt, keep the old single-ticket rule and fold old footers", () => {
  const stamp = "[inbox from rax:@jeffrey · 2026-12-13 16:06] ";
  const old = "\nWork only on this Rax request. For a code change, test the affected behavior, commit only that change, deploy with ac-deploy rax --push and verify production. Report the ticket number and outcome. Keep normal approval checks. If unclear, ask before deploying.";
  const one = ticketPrompt([{ text: stamp + "Rax ticket e49135. even decals" + old }]);
  assert.equal(one.match(/Work only on this Rax request/g).length, 1);
  const many = ticketPrompt([
    { text: stamp + "Rax ticket e49135. even decals" + old },
    { text: stamp + "Rax ticket 037b52. read my last chats" },
    { text: stamp + "Rax ticket 2c8358. keep the say buffer" },
  ]);
  assert.match(many, /^3 Rax tickets arrived together/);
  assert.match(many, /1\. .*e49135\. even decals\n2\. .*037b52.*\n3\. .*2c8358/);
  assert.doesNotMatch(many, /Work only on this Rax request/);
  assert.match(many, /deploy once with ac-deploy rax --push/);
  assert.equal(ticketTask(stamp + "Rax ticket 2c8358. keep the say buffer"), "keep the say buffer");
});

test("a batch asks for task boundaries before delegation and preserves every follow-up", () => {
  const tickets = [
    "Rax ticket abc001. load the bowl decals together",
    "Rax ticket abc002. could that use UDP?",
    "Rax ticket abc003. also make the subtitles smaller",
  ];
  const prompt = ticketPrompt(tickets.map(text => ({ text })));
  for (const ticket of tickets) assert.equal(prompt.split(ticket).length, 2);
  assert.match(prompt, /Before editing or delegating.*group tickets by intended outcome/);
  assert.match(prompt, /clarifications and refinements.*one task, even across files/);
  assert.match(prompt, /independently useful outcomes separate even if they touch the same file/);
  assert.match(prompt, /one helper agent per task/);
  assert.match(prompt, /one scoped commit per task/);
  assert.match(prompt, /Report every ticket number with its outcome/);
  assert.doesNotMatch(prompt, /commit each ticket|per independent ticket/);
});

test("a batch drives the board as one turn, counts tokens once and shows tasks only locally", async t => {
  const slabHome = mkdtempSync(join(tmpdir(), "rl-batch-"));
  const inbox = new Inbox({ slabHome, sessionId: "test" });
  await inbox.open();
  const sent = [], views = [];
  let socket;
  const loop = raxLoop({
    inbox, notify() {}, watch: v => views.push(v), session: { read: () => ({ user: { handle: "jeffrey", sub: "a" } }) },
    provider: () => "codex", machine: "local",
    connect: () => socket = { readyState: 1, send: s => sent.push(JSON.parse(s)), close() {} },
  });
  t.after(async () => { loop.close(false); await inbox.close(); rmSync(slabHome, { recursive: true }); });
  const { board } = loop;
  loop.start();
  const read = data => socket.onmessage({ data: JSON.stringify(data) });
  await read({ type: "lane:listening", handle: "jeffrey" });
  const ids = ["aaaaaaaaaaaaaaaa", "bbbbbbbbbbbbbbbb", "cccccccccccccccc"];
  for (const [i, id] of ids.entries()) await read({ type: "lane:mission", id, task: `secret task ${i}` });
  board.flush();
  assert.deepEqual(views.at(-1).waiting.map(w => w.task), ["secret task 0", "secret task 1", "secret task 2"]);
  board.begin(ids.slice(0, 2).map(id => "rax-" + id));
  board.started();
  board.worker({ type: "collabAgentToolCall", tool: "spawnAgent", receiverThreadIds: ["h1"] }, false);
  board.usage({ metered: true, tokens: 900 });
  board.flush();
  const shown = sent.at(-1);
  assert.equal(shown.waiting, 1);
  assert.deepEqual(shown.tickets.map(t => t.status), ["working", "working", "queued"]);
  assert.equal(shown.tickets.reduce((n, t) => n + (t.tokens || 0), 0), 900);
  assert.equal(shown.tickets[0].helpers, 1);
  assert.equal(views.at(-1).active.tickets.length, 2);
  assert.equal(views.at(-1).active.tickets[1].task, "secret task 1");
  board.finish("done");
  assert.equal(sent.at(-1).tickets.filter(t => t.status === "done").length, 2);
  assert.doesNotMatch(JSON.stringify(sent), /secret/);
  assert.equal(views.at(-1).active, null);
});

test("a follow-up ticket is read with the tickets before it", () => {
  const stamp = "[inbox from rax:@jeffrey · 2026-12-13 20:49] ";
  const recent = [
    { ticket: "091073", task: "can we also bring in a red button behind glass panel u can press to bring on the enemy wave" },
  ];
  const one = ticketPrompt([{ text: stamp + "Rax ticket f26e2b. with all the kidlisp enemies" }], recent);
  assert.match(one, /^Earlier Rax tickets, oldest first, for context only:\n- 091073: can we also bring in a red button/);
  assert.match(one, /amends that ticket: read the two together/);
  assert.match(one, /f26e2b\. with all the kidlisp enemies\nWork only on this Rax request and the earlier ticket it amends, if any\./);
  const alone = ticketPrompt([{ text: stamp + "Rax ticket f26e2b. with all the kidlisp enemies" }]);
  assert.doesNotMatch(alone, /Earlier Rax tickets/);
  assert.match(alone, /Work only on this Rax request\. For a code change/);
  const many = ticketPrompt([
    { text: stamp + "Rax ticket 5c515e. words over head on colored backgrounds" },
    { text: stamp + "Rax ticket 439bce. and dont make them so huge" },
  ], recent);
  assert.match(many, /^Earlier Rax tickets[^]*\n\n2 Rax tickets arrived together/);
  assert.match(many, /A follow-up and the ticket it amends stay with the same worker/);
  const lots = Array.from({ length: 9 }, (_, i) => ({ ticket: "00000" + i, task: "t" + i }));
  assert.equal(ticketPrompt([{ text: "Rax ticket abcdef. x" }], lots).match(/^- /gm).length, 5);
});
