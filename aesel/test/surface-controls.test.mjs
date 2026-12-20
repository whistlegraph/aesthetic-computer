import assert from "node:assert/strict";
import { EventEmitter } from "node:events";
import test from "node:test";
import { createSurfaceControls } from "../src/surface-controls.mjs";

function setup() {
  const session = Object.assign(new EventEmitter(), {
    signedIn: true, handle: "amy", token: async () => "signed-in-token",
  });
  const sockets = [];
  class Socket {
    readyState = 1;
    sent = [];
    constructor(url) {
      this.url = new URL(url);
      sockets.push(this);
    }
    say(message) { this.onmessage?.({ data: JSON.stringify(message) }); }
    send(raw) { this.sent.push(JSON.parse(raw)); }
    close() { this.readyState = 3; this.onclose?.({}); }
  }
  const controls = createSurfaceControls({ session, WebSocketImpl: Socket });
  return { session, sockets, controls, run: (surface, action, extra) => controls.run("ac_surface", { surface, action, ...extra }) };
}

test("Pane attachment waits for a relay status and stays live across turns", async () => {
  const { sockets, run, controls } = setup();
  assert.equal((await run("pane", "status")).status, "idle");
  assert.equal(sockets.length, 0);
  const first = run("pane", "attach");
  const again = run("pane", "attach");
  assert.equal(sockets.length, 1);
  const [socket] = sockets;
  assert.equal(socket.url.searchParams.get("room"), "amy");
  const status = (surfaces) => socket.say({ type: "agent-presence:status", content: { room: "amy", surfaces } });
  status(0);
  assert.equal((await first).status, "waiting");
  assert.equal((await again).surfaces, 0);
  status(2);
  const linked = await run("pane", "status");
  assert.equal(linked.surfaces, 2);
  assert.equal(linked.status, "linked");
  assert.equal(socket.sent.length, 0);
  assert.equal((await run("pane", "detach")).status, "idle");
  assert.equal(socket.readyState, 3);
  controls.close();
});

test("Rax measurements use the retained approved tab, including after a separate status turn", async () => {
  const { sockets, run, controls } = setup();
  const pending = run("rax", "perf");
  const [socket] = sockets;
  assert.equal(socket.sent.length, 0);
  socket.say({ type: "lane:welcome" });
  await Promise.resolve();
  assert.deepEqual(socket.sent.map(m => m.type), ["lane:hello"]);
  socket.say({ type: "lane:asking", handle: "amy" });
  assert.equal((await pending).status, "asking");
  assert.match((await run("rax", "state")).next, /approve/);
  socket.say({ type: "lane:flying", handle: "amy" });
  const reply = async (action, extra, result, verb) => {
    const request = run("rax", action, extra);
    await Promise.resolve();
    const call = socket.sent.at(-1);
    assert.equal(call.verb, verb);
    socket.say({ type: "lane:done", id: call.id, result });
    return request;
  };
  const perf = await reply("perf", {}, { ok: true, backend: "webgpu", pace: { fps: 58, frames: 300 } }, "perf");
  assert.deepEqual([perf.fps, perf.frames, perf.renderer, perf.source], [58, 300, "webgpu", "Rax tab frame stats"]);
  const state = await reply("state", {}, { room: "origin", connected: true, you: { name: "fado" }, said: ["chat"] }, "state");
  assert.equal(state.room, "origin");
  assert.equal(state.you.name, "fado");
  assert.equal(state.said, undefined);
  const profile = await reply("perf", { seconds: 2 }, { mode: "probe", ms: 2000, top: ["render"], pace: { frames: 0, fps: 0 } }, "perf");
  assert.equal(socket.sent.at(-1).args[0].ms, 2000);
  assert.deepEqual(profile.top, ["render"]);
  assert.equal(profile.fps, null);
  assert.equal(sockets.length, 1);
  socket.say({ type: "lane:ended", reason: "the tab took the stick back" });
  socket.close();
  assert.equal((await run("rax", "perf")).reason, "the tab took the stick back");
  assert.equal(sockets.length, 1);
  controls.close();
});

test("sign-out releases both links, including handshakes; a closed controller cannot reopen them", async () => {
  const { session, sockets, run, controls } = setup();
  const pending = [run("pane", "attach"), run("rax", "attach")];
  session.signedIn = false;
  session.emit("change");
  assert.deepEqual((await Promise.all(pending)).map(r => r.status), ["signed-out", "signed-out"]);
  assert.ok(sockets.every(s => s.readyState === 3));
  assert.equal((await run("rax", "perf")).status, "signed-out");
  controls.close();
  assert.equal(session.listenerCount("change"), 0);
  await assert.rejects(run("pane", "attach"), /closed/);
});

const sample = {
  ok: true, mode: "cadence", scene: "prompt-over-rax", focused: true, revision: "abc123456", bootRevision: "abc123456",
  width: 1200, height: 800, dpr: 2, renderer: "webgpu", resting: false,
  ms: 2000, frames: 240, draws: 120, displayFps: 120, drawFps: 60, p95Ms: 8.4, stalls: 0, stallMs: 50,
};

test("one sample waits for a usable tab and compares matching windows only", async t => {
  const { sockets, run, controls, session } = setup();
  t.after(() => controls.close());
  const first = run("rax", "sample", { scene: "prompt-over-rax", revision: "abc1234", focused: true });
  const [socket] = sockets;
  socket.say({ type: "lane:waiting" });
  await Promise.resolve();
  assert.deepEqual(socket.sent, []);
  socket.say({ type: "lane:flying" });
  const answer = async (pending, result) => {
    await Promise.resolve();
    const {verb, args, id} = socket.sent.at(-1);
    assert.equal(verb, "perf");
    assert.equal(args[0].ms, 0);
    assert.ok(args[0].waitMs <= 5000);
    socket.say({type:"lane:done",id,result});
    return pending;
  };
  const a = await answer(first, { ...sample, userAgent: "private", chat: ["private"] });
  assert.equal(socket.sent[0].args[0].revision, "abc1234");
  assert.equal(a.displayFps, 120);
  assert.equal(a.before, undefined);
  assert.equal(a.userAgent, undefined);
  assert.equal(a.chat, undefined);
  const b = await answer(run("rax", "sample"), { ...sample, revision: "def4567", draws:140, drawFps: 70 });
  assert.equal(b.before.drawFps, 60);
  assert.equal(b.before.revision, "abc123456");
  assert.equal(controls.lastSample().drawFps, 70);
  const c = await answer(run("rax", "sample"), { ...sample, focused: false });
  assert.equal(c.before, undefined);
  const stale = await answer(run("rax", "sample", {revision:"1234567"}), sample);
  assert.match(stale.error, /mismatched/);
  const unsupported = await answer(run("rax", "sample"), {ok:true,mode:"frames",pace:{fps:114}});
  assert.match(unsupported.error, /does not support/);
  const timeout = await answer(run("rax", "sample"), {ok:false,mode:"cadence",error:"Wrong scene.",observed:sample});
  assert.equal(timeout.error, "Wrong scene.");
  assert.deepEqual(Object.keys(timeout.observed), ["scene", "revision", "focused"]);
  assert.equal(timeout.displayFps, undefined);
  for (const bad of [{draws: 1000}, {renderer: {raw:"private"}}, {focused:null}, {width:0}, {stalls:300}, {bootRevision:"\x1b[2J"}]) {
    const invalid = await answer(run("rax","sample"),{...sample,...bad});
    assert.match(invalid.error,/mismatched/);
    assert.equal(invalid.drawFps,undefined);
  }
  const odd = await answer(run("rax","sample"),{ok:false,mode:"cadence",error:"oops\x1b[1m\n",observed:{scene:["raw"],revision:{handle:"private"}}});
  assert.deepEqual(odd.observed,{});
  assert.equal(odd.error,"oops [1m");
  session.handle = "new";
  session.emit("change");
  assert.equal(controls.lastSample(), undefined);
});

test("a closed tab can be found again, a release or a pending consent cannot be bypassed", async t => {
  const { sockets, run, controls } = setup();
  t.after(() => controls.close());
  const first = run("rax", "sample");
  sockets[0].say({type:"lane:ended", reason:"the tab closed"});
  assert.equal((await first).reason, "the tab closed");
  const next = run("rax", "sample");
  assert.equal(sockets.length, 2);
  sockets[1].say({type:"lane:asking"});
  assert.equal((await next).status, "asking");
  assert.equal(sockets[1].sent.length, 0);
  sockets[1].say({type:"lane:ended",reason:"the tab took the stick back"});
  assert.equal((await run("rax","sample")).status, "ended");
  assert.equal(sockets.length, 2);
});

test("timeouts and aborts do not leave a new tab search or sample running", async t => {
  const { sockets, run, controls } = setup();
  t.after(() => controls.close());
  const expired = await run("rax", "sample", { waitSeconds: 0 });
  assert.match(expired.error, /in time/);
  assert.equal(expired.status,"idle");
  assert.equal(expired.next,undefined);
  assert.equal(sockets[0].readyState, 3);
  for (const state of ["waiting","flying"]) {
    const controller = new AbortController();
    const pending = controls.run("ac_surface", {surface:"rax",action:"sample"}, {signal:controller.signal});
    const socket = sockets.at(-1);
    socket.say({type:"lane:" + state});
    await Promise.resolve();
    controller.abort();
    await assert.rejects(pending, {name:"AbortError"});
    if (state === "waiting") assert.equal(socket.readyState, 3);
    else {
      assert.deepEqual(socket.sent.at(-1), {type:"lane:cancel",id:socket.sent[0].id});
      socket.say({type:"lane:done",id:socket.sent[0].id,result:sample});
      assert.equal(controls.lastSample(), undefined);
      assert.equal((await run("rax","status")).status, "flying");
    }
  }
  await assert.rejects(run("rax","sample",{waitSeconds:31}), /0–30/);
  await assert.rejects(run("rax","sample",{revision:"HEAD"}), /revision/);
  await assert.rejects(run("rax","perf",{scene:"prompt"}), /sample/);
});
