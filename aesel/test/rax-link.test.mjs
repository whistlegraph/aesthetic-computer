// 🛸 Aesel's end of the rax agent lane (src/rax-link.mjs) against a stand-in lane.
import assert from "node:assert/strict";
import test from "node:test";
import { RaxLink } from "../src/rax-link.mjs";

// A socket that answers the way rax/agent-lane.mjs does.
function laneSocket({ tab = true } = {}) {
  const sockets = [];
  class Socket {
    constructor(url) {
      this.url = url; this.readyState = 1; this.sent = [];
      sockets.push(this);
      queueMicrotask(() => this.say({ type: "lane:welcome" }));
    }
    say(message) { this.onmessage?.({ data: JSON.stringify(message) }); }
    send(raw) {
      const m = JSON.parse(raw);
      this.sent.push(m);
      if (m.type === "lane:hello") this.say(m.token === "good" ? (tab ? { type: "lane:asking", tabs: 1, handle: "amy" } : { type: "lane:waiting", handle: "amy" }) : { type: "lane:ended", reason: "Unauthorized" });
      if (m.type === "lane:do") queueMicrotask(() => this.say({ type: "lane:done", id: m.id, result: { ok: true, verb: m.verb, args: m.args } }));
    }
    close(code, reason) { this.readyState = 3; this.onclose?.({ code, reason }); }
  }
  return { Socket, sockets };
}
const until = async (f) => { for (let i = 0; i < 100 && !f(); i++) await new Promise((r) => setTimeout(r, 2)); assert.ok(f()); };

test("the token goes only after the welcome, then the tab is asked and says yes", async () => {
  const { Socket, sockets } = laneSocket();
  const seen = [];
  const link = new RaxLink({ token: async () => "good", name: "aesel on test", url: "ws://lane/agent", WebSocketImpl: Socket });
  link.on("status", (s) => seen.push(s));
  link.connect();
  assert.equal(sockets[0].sent.length, 0, "nothing is said before the welcome");
  await until(() => link.status === "asking");
  assert.deepEqual(sockets[0].sent[0], { type: "lane:hello", token: "good", name: "aesel on test" });
  assert.equal(link.handle, "amy");
  assert.deepEqual(await link.call("jump"), { ok: false, error: "waiting for a yes in your rax tab" });
  sockets[0].say({ type: "lane:flying", handle: "amy" });
  assert.equal(link.status, "flying");
  assert.deepEqual(await link.call("walkTo", "trampoline"), { ok: true, verb: "walkTo", args: ["trampoline"] });
  assert.deepEqual(await link.call("eval", "x"), { ok: false, error: "no such call: eval" });
  assert.deepEqual(seen, ["connecting", "asking", "flying"]);
});

test("the lane ending says why, and every waiting call is answered", async () => {
  const { Socket, sockets } = laneSocket();
  const link = new RaxLink({ token: async () => "good", WebSocketImpl: Socket, url: "ws://lane/agent" });
  link.connect();
  await until(() => link.status === "asking");
  sockets[0].say({ type: "lane:flying" });
  sockets[0].send = () => {}; // (the tab never answers)
  const waiting = link.call("state");
  sockets[0].say({ type: "lane:ended", reason: "the tab took the stick back" });
  sockets[0].close(1000, "");
  assert.deepEqual(await waiting, { ok: false, error: "the tab took the stick back" });
  assert.equal(link.status, "ended");
  assert.equal(link.reason, "the tab took the stick back");
});

test("signed out, nothing is sent and it ends saying so; a bad token is refused", async () => {
  {
    const { Socket, sockets } = laneSocket();
    const link = new RaxLink({ token: async () => null, WebSocketImpl: Socket, url: "ws://lane/agent" });
    link.connect();
    await until(() => link.status === "ended");
    assert.equal(sockets[0].sent.length, 0);
    assert.match(link.reason, /not signed in/);
  }
  {
    const { Socket, sockets } = laneSocket();
    const link = new RaxLink({ token: async () => "bad", WebSocketImpl: Socket, url: "ws://lane/agent" });
    link.connect();
    await until(() => link.reason === "Unauthorized");
    sockets[0].close(4401, "Unauthorized");
    assert.equal(link.status, "ended");
  }
});

test("no tab yet is waiting, and ending it says goodbye to the lane", async () => {
  const { Socket, sockets } = laneSocket({ tab: false });
  const link = new RaxLink({ token: async () => "good", WebSocketImpl: Socket, url: "ws://lane/agent" });
  link.connect();
  await until(() => link.status === "waiting");
  link.end();
  assert.equal(sockets[0].sent.at(-1).type, "lane:end");
  assert.equal(link.status, "ended");
  assert.equal(link.reason, "you ended it");
});
