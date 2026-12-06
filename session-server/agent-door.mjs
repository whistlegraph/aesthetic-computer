// Agent Door, 26.12.06
// The native Mac app's door (apple/aesthetic.computer ContentView.swift
// `ClaudeIn`: info, eval, shot) reached through this server, for an agent
// that is not on the app's Mac. The app connects out and waits; an agent
// connects, asks, and is answered by the app.
//
// Who may ask whom: both ends say hello with an Auth0 access token, verified
// here as every authed socket on this server is (verifyACToken → /userinfo),
// and an ask is only ever looked up among the apps of the asker's own
// verified `sub`. An app's id is a name within that set and opens nothing by
// itself. The token rides in the first frame, never the address (this server
// logs addresses), and only after this server has said `door:welcome`.
//
// A token is not enough to run JavaScript in someone's app: a piece can hold
// its user's token (`authorize()`). Each ask also carries `at` and `mac`,
// an HMAC over the ask made with a key only the app and its owner's agent
// hold. They pass through here unread and the app checks them, so this server
// cannot make an ask of its own either.

import { createHash, randomBytes } from "node:crypto";

const VERBS = new Set(["info", "eval", "shot"]);
const HELLO_MS = 5000; // A socket that has not said hello by then is dropped.
const VERIFY_TTL_MS = 5 * 60 * 1000; // A verified token is not asked of Auth0 again for this long.
const MAX_VERIFIED = 512;
const MAX_WAITING = 64; // Sockets not yet verified, over the whole server.
const MAX_APPS = 8; // …per user.
const MAX_AGENTS = 8; // …per user.
const MAX_ASKS = 4; // In flight per agent socket.
const MAX_HELLO_BYTES = 8 * 1024;
const MAX_ASK_BYTES = 96 * 1024;
const MAX_JS_BYTES = 64 * 1024;
const MAX_ANSWER_BYTES = 12 * 1024 * 1024; // A picture of a large window, in base64.
const ASK_MS = 30 * 1000;
const AGENT_MS = 2 * 60 * 1000; // An agent socket asks and goes.
const APP_MS = 60 * 60 * 1000; // An app says hello again, with a token still good, every hour.
const NAME = /^[\p{L}\p{N} ._'’-]{1,48}$/u;

function send(ws, type, content) {
  if (ws?.readyState !== 1) return false;
  try { ws.send(JSON.stringify({ type, content })); return true; }
  catch { return false; }
}

function refuse(ws, code, message) {
  send(ws, "door:error", { message });
  try { ws.close?.(code, message); } catch { /* already gone */ }
}

const bytes = (data) => typeof data === "string" ? Buffer.byteLength(data) : data?.length ?? 0;

export class AgentDoorRelay {
  // verify: async (token) → { sub } for a token Auth0 stands behind, or null.
  constructor({ verify, now = () => Date.now(), timers = { setTimeout, clearTimeout } } = {}) {
    this.verify = verify;
    this.now = now;
    this.timers = timers;
    this.apps = new Map(); // sub → Map<id, { ws, name, version, since }>
    this.agents = new Map(); // sub → Set<ws>
    this.asks = new Map(); // ask → { agent, app, id, timer }
    this.verified = new Map(); // sha256(token) → { sub, until }
    this.waiting = 0;
  }

  accepts(url) {
    try { return new URL(url, "http://session").pathname === "/agent-door"; }
    catch { return false; }
  }

  handleConnection(ws, req) {
    if (!this.accepts(req?.url)) return false;
    // This route returns before the ordinary game-socket heartbeat setup.
    ws.isAlive = true;
    ws.on("pong", () => { ws.isAlive = true; });
    // A web page has an Origin; the app and an agent's tool have none.
    if (req.headers?.origin) { refuse(ws, 4403, "Not from a page"); return true; }
    if (this.waiting >= MAX_WAITING) { refuse(ws, 4429, "Busy"); return true; }

    this.waiting += 1;
    // Said first, and waited for: a server without this route (an older deploy, a rollback) treats the
    // socket as a game's and passes its frames on, so neither end sends its token until it hears this.
    send(ws, "door:welcome", {});
    let state = "waiting"; // → "verifying" → "in" | "gone"
    const leaveWaiting = () => { if (state === "waiting" || state === "verifying") this.waiting -= 1; };
    const late = this.timers.setTimeout(() => {
      if (state === "waiting") refuse(ws, 4408, "No hello");
    }, HELLO_MS);

    const hello = async (data) => {
      if (state !== "waiting") return;
      this.timers.clearTimeout(late);
      state = "verifying";
      let message;
      try { message = bytes(data) <= MAX_HELLO_BYTES ? JSON.parse(data.toString()) : null; } catch { message = null; }
      const said = message?.type === "door:hello" ? message.content : null;
      const role = said?.role;
      if ((role !== "app" && role !== "agent") || typeof said.token !== "string" || !said.token) {
        return refuse(ws, 4400, "Bad hello");
      }
      const sub = await this.who(said.token);
      if (state !== "verifying") return; // Closed while Auth0 was asked.
      if (!sub) return refuse(ws, 4401, "Unauthorized");
      this.waiting -= 1;
      state = "in";
      ws.off?.("message", hello);
      if (role === "app") this.seatApp(ws, sub, said);
      else this.seatAgent(ws, sub);
    };
    ws.on("message", hello);
    const gone = () => { this.timers.clearTimeout(late); leaveWaiting(); state = "gone"; };
    ws.on("close", gone);
    ws.on("error", gone);
    return true;
  }

  // → the token's verified sub, or null. Auth0 limits /userinfo, and an
  // agent says hello once an ask, so a good answer is kept five minutes
  // (by the token's hash; a refusal is never kept).
  async who(token) {
    if (token.length > 4096) return null;
    const key = createHash("sha256").update(token).digest("hex");
    const kept = this.verified.get(key);
    if (kept && kept.until > this.now()) return kept.sub;
    this.verified.delete(key);
    let user = null;
    try { user = await this.verify(token); } catch { user = null; }
    const sub = typeof user?.sub === "string" && user.sub ? user.sub : null;
    if (!sub) return null;
    if (this.verified.size >= MAX_VERIFIED) {
      for (const [k, v] of this.verified) if (v.until <= this.now()) this.verified.delete(k);
      if (this.verified.size >= MAX_VERIFIED) this.verified.delete(this.verified.keys().next().value);
    }
    this.verified.set(key, { sub, until: this.now() + VERIFY_TTL_MS });
    return sub;
  }

  seatApp(ws, sub, said) {
    let mine = this.apps.get(sub);
    if (!mine) this.apps.set(sub, (mine = new Map()));
    if (mine.size >= MAX_APPS) return refuse(ws, 4429, "Too many apps");
    const id = randomBytes(6).toString("hex");
    const entry = {
      ws,
      name: typeof said.name === "string" && NAME.test(said.name) ? said.name : "Mac",
      version: typeof said.version === "string" && /^[\w.+ ()-]{1,24}$/.test(said.version) ? said.version : "",
      since: this.now(),
    };
    mine.set(id, entry);
    send(ws, "door:ready", { role: "app", id });

    // The token that seated it runs out; the app comes back with a fresh one.
    const stale = this.timers.setTimeout(() => refuse(ws, 4401, "Say hello again"), APP_MS);
    ws.on("message", (data) => this.answer(ws, data));
    const remove = () => {
      this.timers.clearTimeout(stale);
      if (mine.get(id) !== entry) return;
      mine.delete(id);
      if (mine.size === 0 && this.apps.get(sub) === mine) this.apps.delete(sub);
      for (const [ask, pending] of this.asks) {
        if (pending.app === ws) this.settle(ask, { ok: false, error: "the app left" });
      }
    };
    ws.on("close", remove);
    ws.on("error", remove);
  }

  seatAgent(ws, sub) {
    let mine = this.agents.get(sub);
    if (!mine) this.agents.set(sub, (mine = new Set()));
    if (mine.size >= MAX_AGENTS) return refuse(ws, 4429, "Too many agents");
    mine.add(ws);
    send(ws, "door:ready", { role: "agent", apps: this.list(sub) });

    const done = this.timers.setTimeout(() => refuse(ws, 4408, "Done"), AGENT_MS);
    ws.on("message", (data) => this.ask(ws, sub, data));
    const remove = () => {
      this.timers.clearTimeout(done);
      mine.delete(ws);
      if (mine.size === 0 && this.agents.get(sub) === mine) this.agents.delete(sub);
      for (const [ask, pending] of this.asks) {
        if (pending.agent === ws) this.settle(ask, null);
      }
    };
    ws.on("close", remove);
    ws.on("error", remove);
  }

  // The asker's own apps: all this server will ever tell it of, or send to.
  list(sub) {
    return [...(this.apps.get(sub) || [])].map(([id, app]) =>
      ({ id, name: app.name, version: app.version, since: app.since }));
  }

  ask(ws, sub, data) {
    let message;
    try { message = bytes(data) <= MAX_ASK_BYTES ? JSON.parse(data.toString()) : null; } catch { message = null; }
    if (message?.type === "door:list") return send(ws, "door:ready", { role: "agent", apps: this.list(sub) });
    const said = message?.type === "door:ask" ? message.content : null;
    if (!said) return;
    const id = typeof said.id === "string" || typeof said.id === "number" ? said.id : null;
    const no = (error, more) => send(ws, "door:answer", { id, ok: false, error, ...more });
    if (!VERBS.has(said.verb)) return no("verb is info, eval or shot");
    const js = said.verb === "eval" ? said.js : "";
    if (typeof js !== "string" || Buffer.byteLength(js) > MAX_JS_BYTES) return no("js too large");
    if (said.verb === "eval" && !js.trim()) return no("eval needs js");
    if (!Number.isFinite(said.at) || typeof said.mac !== "string" || !/^[0-9a-f]{64}$/.test(said.mac)) {
      return no("an ask is signed with the app's relay key");
    }

    const mine = this.apps.get(sub);
    const apps = this.list(sub);
    let app = null;
    if (said.to == null) {
      if (apps.length > 1) return no("more than one app: say which with `to`", { apps });
      app = mine && mine.values().next().value;
    } else if (typeof said.to === "string") {
      app = mine?.get(said.to);
    }
    if (!app) return no(said.to == null ? "no app of yours is on the relay" : "no such app", { apps });

    let mineInFlight = 0;
    for (const pending of this.asks.values()) if (pending.agent === ws) mineInFlight += 1;
    if (mineInFlight >= MAX_ASKS) return no("too many asks at once");

    const ask = randomBytes(8).toString("hex");
    const timer = this.timers.setTimeout(
      () => this.settle(ask, { ok: false, error: "the app did not answer" }), ASK_MS);
    this.asks.set(ask, { agent: ws, app: app.ws, id, timer });
    if (!send(app.ws, "door:ask", { ask, verb: said.verb, js, at: said.at, mac: said.mac })) {
      this.settle(ask, { ok: false, error: "the app left" });
    }
  }

  // An app's reply, taken only for an ask this server put to that same app.
  answer(ws, data) {
    const size = bytes(data);
    let message = null;
    if (size <= MAX_ANSWER_BYTES) {
      try { message = JSON.parse(data.toString()); } catch { message = null; }
    }
    if (size > MAX_ANSWER_BYTES) {
      // Too large to read: fail whichever of this app's asks is oldest.
      for (const [ask, pending] of this.asks) {
        if (pending.app === ws) return this.settle(ask, { ok: false, error: "answer too large" });
      }
      return;
    }
    const said = message?.type === "door:answer" ? message.content : null;
    const pending = typeof said?.ask === "string" ? this.asks.get(said.ask) : null;
    if (!pending || pending.app !== ws) return;
    const reply = { ok: said.ok === true };
    if ("value" in said) reply.value = said.value;
    if (typeof said.error === "string") reply.error = said.error.slice(0, 2000);
    if (typeof said.png === "string") reply.png = said.png;
    this.settle(said.ask, reply);
  }

  settle(ask, reply) {
    const pending = this.asks.get(ask);
    if (!pending) return;
    this.asks.delete(ask);
    this.timers.clearTimeout(pending.timer);
    if (reply) send(pending.agent, "door:answer", { id: pending.id, ...reply });
  }
}

export const AGENT_DOOR_LIMITS = Object.freeze({
  HELLO_MS, VERIFY_TTL_MS, MAX_WAITING, MAX_APPS, MAX_AGENTS, MAX_ASKS,
  MAX_HELLO_BYTES, MAX_ASK_BYTES, MAX_JS_BYTES, MAX_ANSWER_BYTES, ASK_MS, AGENT_MS, APP_MS,
});
