import test from "node:test";
import assert from "node:assert/strict";
import { EventEmitter } from "node:events";
import { AgentDoorRelay, AGENT_DOOR_LIMITS } from "./agent-door.mjs";

class FakeSocket extends EventEmitter {
  constructor() { super(); this.readyState = 1; this.sent = []; this.closed = null; }
  send(value) { this.sent.push(JSON.parse(value)); }
  close(code, reason) { if (this.readyState === 3) return; this.readyState = 3; this.closed = { code, reason }; this.emit("close"); }
  say(type, content) { this.emit("message", Buffer.from(JSON.stringify({ type, content }))); }
}

// Tokens "a1", "a2" are user A's, "b1" is user B's; anything else is no one's.
const USERS = { a1: "auth0|A", a2: "auth0|A", b1: "auth0|B" };
function relay(extra = {}) {
  const timers = [];
  const door = new AgentDoorRelay({
    verify: async (token) => (USERS[token] ? { sub: USERS[token] } : null),
    timers: {
      setTimeout: (fn, ms) => { const t = { fn, ms, live: true }; timers.push(t); return t; },
      clearTimeout: (t) => { if (t) t.live = false; },
    },
    ...extra,
  });
  const fire = (ms) => timers.filter((t) => t.live && t.ms === ms).forEach((t) => { t.live = false; t.fn(); });
  return { door, fire };
}
const req = (headers = {}) => ({ url: "/agent-door", headers });
const tick = () => new Promise((r) => setImmediate(r));
const last = (ws) => ws.sent[ws.sent.length - 1];
const MAC = "0".repeat(64);
const signed = (more) => ({ at: 1, mac: MAC, ...more });

async function join(door, role, token, more = {}) {
  const ws = new FakeSocket();
  assert.equal(door.handleConnection(ws, req()), true);
  ws.say("door:hello", { role, token, ...more });
  await tick();
  return ws;
}

test("only /agent-door is claimed, and a page is refused", () => {
  const { door } = relay();
  assert.equal(door.handleConnection(new FakeSocket(), { url: "/agent-presence?room=x", headers: {} }), false);
  const page = new FakeSocket();
  assert.equal(door.handleConnection(page, req({ origin: "https://evil.example" })), true);
  assert.equal(page.closed.code, 4403);
});

test("no hello, a bad hello and a bad token are all refused, and nothing is seated", async () => {
  const { door, fire } = relay();
  const silent = new FakeSocket();
  door.handleConnection(silent, req());
  fire(AGENT_DOOR_LIMITS.HELLO_MS);
  assert.equal(silent.closed.code, 4408);

  const odd = new FakeSocket();
  door.handleConnection(odd, req());
  odd.say("door:ask", signed({ id: 1, verb: "eval", js: "return 1" }));
  await tick();
  assert.equal(odd.closed.code, 4400);

  for (const token of ["nobody", "", undefined, { $ne: 1 }]) {
    const ws = await join(door, "agent", token);
    assert.ok([4400, 4401].includes(ws.closed.code));
  }
  const noRole = await join(door, "viewer", "a1");
  assert.equal(noRole.closed.code, 4400);
  assert.equal(door.apps.size, 0);
  assert.equal(door.agents.size, 0);
  assert.equal(door.waiting, 0);
});

test("an agent's ask reaches its own user's app and the answer comes back", async () => {
  const { door } = relay();
  const app = await join(door, "app", "a1", { name: "blueberry", version: "1.4" });
  const { id } = last(app).content;
  assert.match(id, /^[0-9a-f]{12}$/);

  const agent = await join(door, "agent", "a2"); // Another token of the same user.
  assert.deepEqual(last(agent).content.apps.map((a) => [a.id, a.name, a.version]), [[id, "blueberry", "1.4"]]);

  agent.say("door:ask", { id: "q1", verb: "eval", js: "return 1 + 1", at: 1765000000000, mac: "ab".repeat(32) });
  const put = last(app);
  assert.equal(put.type, "door:ask");
  assert.deepEqual({ ...put.content, ask: undefined },
    { ask: undefined, verb: "eval", js: "return 1 + 1", at: 1765000000000, mac: "ab".repeat(32) });

  app.say("door:answer", { ask: put.content.ask, ok: true, value: 2 });
  assert.deepEqual(last(agent), { type: "door:answer", content: { id: "q1", ok: true, value: 2 } });
  assert.equal(door.asks.size, 0);
});

test("another user's agent neither sees nor reaches the app, even with its id", async () => {
  const { door } = relay();
  const app = await join(door, "app", "a1");
  const { id } = last(app).content;
  const before = app.sent.length;

  const stranger = await join(door, "agent", "b1");
  assert.deepEqual(last(stranger).content.apps, []);
  stranger.say("door:ask", signed({ id: 1, to: id, verb: "eval", js: "return document.cookie" }));
  assert.deepEqual(last(stranger).content, { id: 1, ok: false, error: "no such app", apps: [] });
  stranger.say("door:ask", signed({ id: 2, verb: "shot" }));
  assert.equal(last(stranger).content.ok, false);
  stranger.say("door:list");
  assert.deepEqual(last(stranger).content.apps, []);
  for (const to of [{ $ne: null }, ["__proto__"], 0, "__proto__", "constructor"]) {
    stranger.say("door:ask", signed({ id: 3, to, verb: "info" }));
    assert.equal(last(stranger).content.ok, false);
  }
  assert.equal(app.sent.length, before); // Nothing was put to the app.
});

test("an app cannot answer an ask that was put to another app", async () => {
  const { door } = relay();
  const mine = await join(door, "app", "a1");
  const other = await join(door, "app", "b1");
  const agent = await join(door, "agent", "a1");
  agent.say("door:ask", signed({ id: 1, verb: "info" }));
  const { ask } = last(mine).content;
  const before = agent.sent.length;
  other.say("door:answer", { ask, ok: true, value: "forged" });
  assert.equal(agent.sent.length, before);
  mine.say("door:answer", { ask, ok: true, value: "real" });
  assert.equal(last(agent).content.value, "real");
  mine.say("door:answer", { ask, ok: true, value: "again" }); // Once only.
  assert.equal(last(agent).content.value, "real");
});

test("an ask is bounded: verb, size, signature, which app, how many at once", async () => {
  const { door } = relay();
  const agent = await join(door, "agent", "a1");
  const refused = (content) => { agent.say("door:ask", content); return last(agent).content; };

  assert.match(refused(signed({ id: 1, verb: "info" })).error, /no app of yours/);
  const one = await join(door, "app", "a1");
  assert.match(refused(signed({ id: 1, verb: "rm" })).error, /verb/);
  assert.match(refused(signed({ id: 1, verb: "eval", js: " " })).error, /needs js/);
  assert.match(refused(signed({ id: 1, verb: "eval", js: "x".repeat(AGENT_DOOR_LIMITS.MAX_JS_BYTES + 1) })).error, /too large/);
  assert.match(refused({ id: 1, verb: "info" }).error, /signed/);
  assert.match(refused({ id: 1, verb: "info", at: 1, mac: "zz" }).error, /signed/);
  assert.equal(one.sent.length, 2); // Only its door:welcome and door:ready.

  const two = await join(door, "app", "a1");
  const which = refused(signed({ id: 1, verb: "info" }));
  assert.match(which.error, /say which/);
  assert.equal(which.apps.length, 2);
  agent.say("door:ask", signed({ id: 2, verb: "info", to: last(two).content.id }));
  assert.equal(last(two).type, "door:ask");

  two.close();
  assert.deepEqual(last(agent).content, { id: 2, ok: false, error: "the app left" });
  for (let i = 0; i < AGENT_DOOR_LIMITS.MAX_ASKS; i++) agent.say("door:ask", signed({ id: 10 + i, verb: "info" }));
  assert.match(refused(signed({ id: 99, verb: "info" })).error, /too many/);
});

test("an app that never answers times the ask out; an oversized answer fails it", async () => {
  const { door, fire } = relay();
  const app = await join(door, "app", "a1");
  const agent = await join(door, "agent", "a1");
  agent.say("door:ask", signed({ id: 1, verb: "shot" }));
  fire(AGENT_DOOR_LIMITS.ASK_MS);
  assert.deepEqual(last(agent).content, { id: 1, ok: false, error: "the app did not answer" });

  agent.say("door:ask", signed({ id: 2, verb: "shot" }));
  app.emit("message", Buffer.alloc(AGENT_DOOR_LIMITS.MAX_ANSWER_BYTES + 1, 0x20));
  assert.deepEqual(last(agent).content, { id: 2, ok: false, error: "answer too large" });
  assert.equal(door.asks.size, 0);
});

test("sockets are bounded and leave nothing behind", async () => {
  const { door, fire } = relay();
  const apps = [];
  for (let i = 0; i < AGENT_DOOR_LIMITS.MAX_APPS; i++) apps.push(await join(door, "app", "a1"));
  assert.equal((await join(door, "app", "a1")).closed.code, 4429);
  assert.equal(last(await join(door, "app", "b1")).type, "door:ready"); // Another user's count is its own.

  fire(AGENT_DOOR_LIMITS.APP_MS); // The hour is up: every app is told to say hello again.
  assert.equal(apps[0].closed.code, 4401);
  assert.equal(door.apps.size, 0);

  const agent = await join(door, "agent", "a1");
  fire(AGENT_DOOR_LIMITS.AGENT_MS);
  assert.equal(agent.closed.code, 4408);
  assert.equal(door.agents.size, 0);

  const held = [];
  for (let i = 0; i < AGENT_DOOR_LIMITS.MAX_WAITING; i++) { const ws = new FakeSocket(); door.handleConnection(ws, req()); held.push(ws); }
  const over = new FakeSocket();
  door.handleConnection(over, req());
  assert.equal(over.closed.code, 4429);
  held.forEach((ws) => ws.close());
  assert.equal(door.waiting, 0);
});

test("a verified token is asked of Auth0 once in five minutes; a refused one every time", async () => {
  let asked = 0, time = 0;
  const { door } = relay({ now: () => time });
  door.verify = async (token) => { asked += 1; return USERS[token] ? { sub: USERS[token] } : null; };
  await join(door, "agent", "a1");
  await join(door, "agent", "a1");
  assert.equal(asked, 1);
  time += AGENT_DOOR_LIMITS.VERIFY_TTL_MS + 1;
  await join(door, "agent", "a1");
  assert.equal(asked, 2);
  await join(door, "agent", "nobody");
  await join(door, "agent", "nobody");
  assert.equal(asked, 4);
});

test("the relay says welcome before anything is asked of it", () => {
  const { door } = relay();
  const ws = new FakeSocket();
  assert.equal(door.handleConnection(ws, req()), true);
  assert.equal(ws.sent.length, 1);
  assert.equal(ws.sent[0].type, "door:welcome"); // Each end waits for this before it sends its token.
});
