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
