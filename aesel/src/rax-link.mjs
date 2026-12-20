// 🛸 Aesel's end of the rax agent lane (rax/agent-lane.mjs, 2026-12-09). It
// dials the rax server with the person's AC token; the rax tab they have open
// asks them to let Aesel fly (⏎ there); then each call is one of that page's
// own agent calls (rax/agent.mjs): state, describe, walkTo, look, move, stop,
// use, drop, jump, say. The page runs them and answers; the room sees a
// player. The tab can take the stick back at any time, and then this ends.
//
// status: connecting → waiting (no tab signed in yet) → asking (⏎ in rax)
//         → flying → ended (reason)

import { EventEmitter } from "node:events";

export const RAX_AGENT_URL = "wss://aesthetic.computer/rax/agent";
export const RAX_VERBS = Object.freeze(["state", "describe", "walkTo", "look", "move", "stop", "use", "drop", "jump", "say", "perf", "stats"]);
const CALL_MS = 50_000; // (the lane gives a call 45 s: a walk 30, a held stick 20)

export class RaxLink extends EventEmitter {
  // token: async () → the AC access token. name: what the rax tab is told is asking.
  // drone: a guest drone's name, for the keeper alone: that signed-out screen is read (state, describe, perf), with no ⏎ there.
  constructor({ token, name = "aesel", drone = null, url = process.env.AESEL_RAX_URL || RAX_AGENT_URL, WebSocketImpl = globalThis.WebSocket, callMs = CALL_MS } = {}) {
    super();
    Object.assign(this, { tokenOf: token, name, drone, url, WebSocketImpl, callMs });
    this.status = "idle";
    this.reason = "";
    this.handle = null;
    this.socket = null;
    this.next = 1;
    this.pending = new Map(); // id → finish(result)
  }

  set(status, extra = {}) {
    Object.assign(this, extra);
    this.status = status;
    this.emit("status", status, this);
  }

  connect() {
    if (this.socket) return;
    if (typeof this.WebSocketImpl !== "function") return this.finish("this runtime has no WebSocket");
    this.set("connecting");
    let socket;
    try { socket = new this.WebSocketImpl(this.url); } catch (error) { return this.finish(error?.message || "could not dial rax"); }
    this.socket = socket;
    socket.onmessage = (event) => void this.hear(event.data);
    socket.onclose = (event) => this.finish(this.reason || event?.reason || "rax closed the line");
    socket.onerror = () => { if (this.status === "connecting") this.reason = "could not reach rax"; };
  }

  async hear(raw) {
    if (this.status === "ended") return;
    let message;
    try { message = JSON.parse(typeof raw === "string" ? raw : Buffer.from(raw).toString()); } catch { return; }
    switch (message?.type) {
      case "lane:welcome": {
        // The token goes only after the welcome: a server without the lane never sees it.
        let token = null;
        try { token = await this.tokenOf?.(); } catch {}
        if (!token) { this.reason = "not signed in — run /login"; return this.socket?.close(); }
        return this.send({ type: "lane:hello", token, name: this.name, ...(this.drone ? { drone: this.drone } : {}) });
      }
      case "lane:waiting": return this.set("waiting", { handle: message.handle || this.handle });
      case "lane:asking": return this.set("asking", { handle: message.handle || this.handle });
      case "lane:flying": return this.set("flying", { handle: message.handle || this.handle });
      case "lane:done": {
        return this.pending.get(message.id)?.(message.result ?? null);
      }
      case "lane:ended": return this.finish(message.reason || "ended");
    }
  }

  send(message) {
    if (this.socket?.readyState !== 1) return false;
    try { this.socket.send(JSON.stringify(message)); return true; } catch { return false; }
  }

  // One of the page's calls; always resolves, with { ok: false, error } when it could not be made.
  call(verb, ...args) {
    return this.request(verb, args);
  }

  request(verb, args, { signal, timeoutMs = this.callMs } = {}) {
    if (!RAX_VERBS.includes(verb)) return Promise.resolve({ ok: false, error: `no such call: ${verb}` });
    if (this.status !== "flying") return Promise.resolve({ ok: false, error: this.status === "asking" ? "waiting for a yes in your rax tab" : "not flying" });
    const id = this.next++;
    return new Promise((resolve) => {
      const finish = result => {
        if (!this.pending.delete(id)) return;
        clearTimeout(timer);
        signal?.removeEventListener("abort", cancel);
        resolve(result);
      };
      const cancel = () => {
        if (verb === "perf" && args[0]?.sampleMs !== undefined) this.send({ type: "lane:cancel", id });
        finish({ ok: false, error: signal?.aborted ? "cancelled" : "no answer from rax" });
      };
      const timer = setTimeout(cancel, Math.min(timeoutMs, this.callMs));
      timer.unref?.();
      this.pending.set(id, finish);
      if (signal?.aborted) return finish({ ok: false, error: "cancelled" });
      signal?.addEventListener("abort", cancel, { once: true });
      if (!this.send({ type: "lane:do", id, verb, args })) {
        finish({ ok: false, error: "the line to rax is down" });
      }
    });
  }

  inFlight() { return this.pending.size; }

  end() {
    this.send({ type: "lane:end" });
    this.reason ||= "you ended it";
    try { this.socket?.close(1000, "done"); } catch {}
    this.finish(this.reason);
  }

  finish(reason) {
    if (this.status === "ended") return;
    for (const finish of this.pending.values()) finish({ ok: false, error: reason });
    this.socket = null;
    this.set("ended", { reason });
  }
}
