#!/usr/bin/env node
// gate.mjs — one Signal device on this computer, used by NCCd on others.
//
// signal-cli here is a linked device of one person's Signal account. The gate
// runs it as a daemon and lets that person's NCCd windows elsewhere read and
// write through it, so those computers need no Signal link of their own.
//
// Only the club's groups pass. A window gets their messages and can send to
// them; nothing else of the account (no 1:1 chats, no other groups, no other
// group's names) leaves this computer. A window proves who it is with an
// aesthetic.computer login: its bearer token goes to hi.aesthetic.computer's
// /userinfo, and the `sub` that comes back must be in config.allow.
//
// HTTP, on 127.0.0.1 (Caddy puts it at https://<host>/nccd/):
//   GET  /hello                      {uuid, number, version}
//   GET  /events?after=N             waits up to 25 s: {seq, events: [JSON lines]}
//   POST /rpc {id, method, params}   a JSON-RPC reply. version, setGroups,
//                                    listGroups, listContacts, send, requestContacts
//   GET  /attachment/<id>            a picture or file of a club message
//   GET  /nela[?fresh=1]             the owner's club login: {cookies, hosts} for the
//                                    wiki, Authentik and the forge (nela.mjs), if
//                                    ~/.config/nccd-gate/nela.json has {user, password}
//
// The events are the engine's (signal-cli's) own lines, so NCCd reads them as
// it reads its own engine. The club's messages of the last keepDays are kept
// here, sealed (AES-256-GCM, the key in a 0600 file beside them), so a window
// that opens gets what it missed. A message that disappears or is deleted for
// everyone goes from the buffer too.
//
// Config ~/.config/nccd-gate/config.json:
//   {"account": "+1…", "allow": ["auth0|…"], "match": ["nela computer club", …],
//    "groups": ["<extra group id>"], "port": 7841, "keepDays": 14}
//
// Other programs on this computer reach the same account through the daemon
// with signal-cli.mjs (a plain `signal-cli` call would wait on the lock).

import { Nela } from "./nela.mjs";
import { spawn } from "node:child_process";
import { createServer } from "node:http";
import { connect } from "node:net";
import { createCipheriv, createDecipheriv, createHash, randomBytes } from "node:crypto";
import {
  appendFileSync, chmodSync, createReadStream, existsSync, mkdirSync, readFileSync,
  renameSync, rmSync, statSync, writeFileSync,
} from "node:fs";
import { homedir } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

export const VERSION = "nccd-gate 1";
const HOME = homedir();
const USERINFO = "https://hi.aesthetic.computer/userinfo";
const WAIT_MS = 25_000;
const MAX_EVENTS = 5000;
const PAGE = 500;

// ─── which messages are the club's ──────────────────────────────────────────

// The group a message belongs to, whether a member sent it or the account did.
export function groupOf(envelope) {
  return envelope?.dataMessage?.groupInfo?.groupId ?? envelope?.syncMessage?.sentMessage?.groupInfo?.groupId ?? null;
}

// The club's part of an envelope, or null. Only what NCCd reads goes on.
export function clubEnvelope(envelope, club) {
  const gid = groupOf(envelope);
  if (!gid || !club.has(gid)) return null;
  const out = {};
  for (const k of ["source", "sourceNumber", "sourceUuid", "sourceName", "sourceDevice", "timestamp", "serverReceivedTimestamp"]) {
    if (envelope[k] !== undefined) out[k] = envelope[k];
  }
  if (envelope.dataMessage) out.dataMessage = envelope.dataMessage;
  else out.syncMessage = { sentMessage: envelope.syncMessage.sentMessage };
  return out;
}

export function isClubGroup(g, patterns, extra = []) {
  if (!g?.id || g.isMember === false) return false;
  if (extra.includes(g.id)) return true;
  const name = String(g.name || "").toLowerCase();
  return patterns.some((p) => p && name.includes(String(p).toLowerCase()));
}

// What a window is told of a club group.
export function groupView(g) {
  const out = {};
  for (const k of ["id", "name", "description", "isMember", "isBlocked", "members", "admins", "permissionSendMessage", "messageExpirationTime"]) {
    if (g[k] !== undefined) out[k] = g[k];
  }
  return out;
}

// "start:length:uuid" (what send takes) → signal-cli's mention objects.
export function mentionObjects(list = []) {
  return list.flatMap((m) => {
    const [start, length, ...rest] = String(m).split(":");
    const uuid = rest.join(":");
    const s = Number(start), l = Number(length);
    return Number.isInteger(s) && Number.isInteger(l) && uuid ? [{ start: s, length: l, uuid }] : [];
  });
}

// When a buffered event's message is gone: it disappeared, or is past keeping.
export function expiry(event, keepMs, at) {
  const env = event?.params?.envelope;
  const m = env?.dataMessage ?? env?.syncMessage?.sentMessage;
  const life = m?.expiresInSeconds > 0 ? (m.timestamp ?? env.timestamp) + m.expiresInSeconds * 1000 : Infinity;
  return Math.min(life, at + keepMs);
}

// ─── the sealed buffer ──────────────────────────────────────────────────────

export function seal(key, text) {
  const iv = randomBytes(12);
  const c = createCipheriv("aes-256-gcm", key, iv);
  const body = Buffer.concat([c.update(text, "utf8"), c.final()]);
  return "1:" + Buffer.concat([iv, body, c.getAuthTag()]).toString("base64");
}

export function unseal(key, line) {
  if (!line.startsWith("1:")) return null;
  try {
    const raw = Buffer.from(line.slice(2), "base64");
    const d = createDecipheriv("aes-256-gcm", key, raw.subarray(0, 12));
    d.setAuthTag(raw.subarray(raw.length - 16));
    return Buffer.concat([d.update(raw.subarray(12, raw.length - 16)), d.final()]).toString("utf8");
  } catch {
    return null;
  }
}

export class Kept {
  // dir: null keeps it in memory only (the tests).
  constructor({ dir = null, keepMs, now = Date.now }) {
    this.dir = dir;
    this.keepMs = keepMs;
    this.now = now;
    this.entries = []; // {seq, exp, line}
    this.seq = 0;
    this.files = new Set(); // attachment ids of buffered messages
    if (dir) {
      mkdirSync(dir, { recursive: true, mode: 0o700 });
      const keyFile = join(dir, "key");
      if (!existsSync(keyFile)) writeFileSync(keyFile, randomBytes(32), { mode: 0o600 });
      this.key = readFileSync(keyFile);
      this.file = join(dir, "buffer.jsonl");
      this.seqFile = join(dir, "seq");
      if (existsSync(this.seqFile)) this.seq = Number(readFileSync(this.seqFile, "utf8")) || 0;
      if (existsSync(this.file)) {
        for (const line of readFileSync(this.file, "utf8").split("\n")) {
          const text = line && unseal(this.key, line);
          if (!text) continue;
          try {
            const e = JSON.parse(text);
            this.entries.push(e);
            this.seq = Math.max(this.seq, e.seq);
          } catch {}
        }
      }
      this.prune();
    }
  }

  add(event) {
    const at = this.now();
    const exp = expiry(event, this.keepMs, at);
    if (exp <= at) return null;
    const env = event.params.envelope;
    const del = env.dataMessage?.remoteDelete?.timestamp ?? env.syncMessage?.sentMessage?.remoteDelete?.timestamp;
    if (del) this.forget(del, env.sourceUuid);
    const e = { seq: ++this.seq, exp, line: JSON.stringify(event) };
    this.entries.push(e);
    this.note(e);
    if (this.dir) {
      appendFileSync(this.file, seal(this.key, JSON.stringify(e)) + "\n", { mode: 0o600 });
      writeFileSync(this.seqFile, String(this.seq), { mode: 0o600 });
    }
    if (this.entries.length > MAX_EVENTS) this.prune();
    return e;
  }

  // A message deleted for everyone: its copy goes from here.
  forget(ts, author) {
    const before = this.entries.length;
    this.entries = this.entries.filter((e) => {
      const env = JSON.parse(e.line).params.envelope;
      const m = env.dataMessage ?? env.syncMessage?.sentMessage;
      return !(m?.timestamp === ts && env.sourceUuid === author && !m.remoteDelete);
    });
    if (this.entries.length !== before) this.rewrite();
  }

  note(e) {
    const env = JSON.parse(e.line).params.envelope;
    const m = env.dataMessage ?? env.syncMessage?.sentMessage;
    for (const a of m?.attachments || []) if (a?.id) this.files.add(a.id);
  }

  prune() {
    const at = this.now();
    const kept = this.entries.filter((e) => e.exp > at).slice(-MAX_EVENTS);
    const changed = kept.length !== this.entries.length;
    this.entries = kept;
    if (changed) this.rewrite();
    this.files = new Set();
    for (const e of this.entries) this.note(e);
  }

  rewrite() {
    if (!this.dir) return;
    const tmp = this.file + ".tmp";
    writeFileSync(tmp, this.entries.map((e) => seal(this.key, JSON.stringify(e)) + "\n").join(""), { mode: 0o600 });
    renameSync(tmp, this.file);
  }

  after(seq) {
    const at = this.now();
    // A window that is ahead of this buffer (it was wiped) starts again.
    const from = seq > this.seq ? 0 : seq;
    return this.entries.filter((e) => e.seq > from && e.exp > at).slice(0, PAGE);
  }
}

// ─── the gate ───────────────────────────────────────────────────────────────

export class Gate {
  // signal: {call(method, params) → Promise}; me: {uuid, number}
  constructor({ conf, signal, me, buffer, fetch = globalThis.fetch, now = Date.now }) {
    this.conf = conf;
    this.signal = signal;
    this.me = me;
    this.buffer = buffer;
    this.fetch = fetch;
    this.now = now;
    this.allow = new Set(conf.allow || []);
    this.patterns = conf.match || ["nela computer club", "computer club", "ncc"];
    this.extra = conf.groups || [];
    this.club = new Map(); // id → group
    this.waiting = new Set();
    this.who = new Map(); // sha256(token) → {sub, until}
  }

  async refreshGroups() {
    const all = await this.signal.call("listGroups", {});
    const club = new Map();
    for (const g of Array.isArray(all) ? all : []) if (isClubGroup(g, this.patterns, this.extra)) club.set(g.id, g);
    this.club = club;
    return club;
  }

  // A line from signal-cli: a message of a club group is kept and passed on.
  heard(msg) {
    if (msg?.method !== "receive") return null;
    const env = clubEnvelope(msg.params?.envelope, this.club);
    if (!env) return null;
    const e = this.buffer.add({ jsonrpc: "2.0", method: "receive", params: { envelope: env } });
    if (e) this.wake();
    return e;
  }

  wake() {
    for (const w of [...this.waiting]) w();
  }

  // The token's owner, if they may come in. Answers are kept 15 minutes (a refusal, 1).
  async allowed(header) {
    const token = /^Bearer (.+)$/.exec(header || "")?.[1];
    if (!token) return false;
    const h = createHash("sha256").update(token).digest("hex");
    const known = this.who.get(h);
    if (known && known.until > this.now()) return known.ok;
    const r = await this.fetch(USERINFO, { headers: { authorization: `Bearer ${token}` }, signal: AbortSignal.timeout(10_000) });
    if (r.status === 401 || r.status === 403) {
      this.who.set(h, { ok: false, until: this.now() + 60_000 });
      return false;
    }
    if (!r.ok) throw new Error(`aesthetic.computer did not answer (${r.status})`);
    const { sub } = await r.json();
    const ok = this.allow.has(sub);
    if (this.who.size > 200) this.who.clear();
    this.who.set(h, { ok, until: this.now() + (ok ? 15 * 60_000 : 60_000) });
    return ok;
  }

  async rpc({ id, method, params = {} }) {
    const reply = (result) => ({ jsonrpc: "2.0", id, result });
    const refuse = (message) => ({ jsonrpc: "2.0", id, error: { code: -32000, message } });
    switch (method) {
      case "version":
        return reply({ version: VERSION });
      case "setGroups": // the gate decides which groups are the club's; a window's list changes nothing
      case "requestContacts":
        return reply({});
      case "listGroups":
        return reply([...(await this.refreshGroups()).values()].map(groupView));
      case "listContacts": {
        const members = new Set([this.me.uuid]);
        for (const g of this.club.values()) for (const m of g.members || []) if (m?.uuid) members.add(m.uuid);
        const all = await this.signal.call("listContacts", {});
        return reply((Array.isArray(all) ? all : []).filter((c) => members.has(c.uuid)));
      }
      case "send": {
        const gid = params.groupId;
        if (!this.club.has(gid)) await this.refreshGroups();
        if (!this.club.has(gid)) return refuse("that is not one of the club's groups");
        const message = typeof params.message === "string" ? params.message : "";
        if (!message) return refuse("an empty message");
        const mention = Array.isArray(params.mention) ? params.mention.map(String) : [];
        const sent = { groupId: gid, message };
        if (mention.length) sent.mention = mention;
        const result = await this.signal.call("send", sent);
        const ts = result?.timestamp;
        // Signal does not send this device its own message back; the other windows get it from here.
        if (ts) {
          const life = Number(this.club.get(gid)?.messageExpirationTime) || 0;
          const sentMessage = { timestamp: ts, message, groupInfo: { groupId: gid, type: "DELIVER" } };
          if (mention.length) sentMessage.mentions = mentionObjects(mention);
          if (life > 0) sentMessage.expiresInSeconds = life;
          this.heard({
            method: "receive",
            params: { envelope: { source: this.me.number, sourceNumber: this.me.number, sourceUuid: this.me.uuid, timestamp: ts, syncMessage: { sentMessage } } },
          });
        }
        return reply({ timestamp: ts });
      }
      case "unlink":
        return refuse("this computer uses the Signal device on the gate; unlink that from Signal on your phone");
      default:
        return refuse(`the gate does not offer ${method}`);
    }
  }

  // Wait for events after `seq`, up to WAIT_MS.
  events(seq, wait = WAIT_MS) {
    const now = this.buffer.after(seq);
    if (now.length || wait <= 0) return Promise.resolve(page(now, this.buffer.seq));
    return new Promise((resolve) => {
      const done = () => {
        clearTimeout(timer);
        this.waiting.delete(done);
        resolve(page(this.buffer.after(seq), this.buffer.seq));
      };
      const timer = setTimeout(done, wait);
      this.waiting.add(done);
    });
  }
}

function page(entries, seq) {
  return { seq: entries.length ? entries[entries.length - 1].seq : seq, events: entries.map((e) => e.line) };
}

// ─── HTTP ───────────────────────────────────────────────────────────────────

export function handler(gate, { attachments, nela = null }) {
  return async (req, res) => {
    const send = (status, body, type = "application/json") => {
      res.writeHead(status, { "content-type": type, "cache-control": "no-store" });
      res.end(typeof body === "string" ? body : JSON.stringify(body));
    };
    try {
      if (!(await gate.allowed(req.headers.authorization))) return send(401, { error: "sign in with aesthetic.computer" });
    } catch (e) {
      return send(503, { error: e.message });
    }
    const url = new URL(req.url, "http://gate");
    try {
      if (req.method === "GET" && url.pathname === "/hello") {
        return send(200, { uuid: gate.me.uuid, number: gate.me.number, version: VERSION, nela: Boolean(nela) });
      }
      if (req.method === "GET" && url.pathname === "/events") {
        const after = Math.max(0, Number(url.searchParams.get("after")) || 0);
        let gone = false;
        req.on("close", () => (gone = true));
        const out = await gate.events(after);
        return gone ? undefined : send(200, out);
      }
      if (req.method === "POST" && url.pathname === "/rpc") {
        let text = "";
        for await (const chunk of req) {
          text += chunk;
          if (text.length > 64_000) return send(413, { error: "too long" });
        }
        let body;
        try {
          body = JSON.parse(text);
        } catch {
          return send(400, { error: "not JSON" });
        }
        return send(200, await gate.rpc(body));
      }
      if (req.method === "GET" && url.pathname === "/nela") {
        if (!nela) return send(404, { error: "this gate keeps no club login" });
        try {
          const { cookies, hosts } = await nela.session({ fresh: url.searchParams.get("fresh") === "1" });
          return send(200, { cookies, hosts });
        } catch (e) {
          return send(502, { error: e.message });
        }
      }
      const file = /^\/attachment\/([\w.-]+)$/.exec(url.pathname)?.[1];
      if (req.method === "GET" && file) {
        if (!gate.buffer.files.has(file)) return send(404, { error: "no such file" });
        const path = join(attachments, file);
        if (!existsSync(path)) return send(404, { error: "not downloaded" });
        res.writeHead(200, { "content-type": "application/octet-stream", "content-length": statSync(path).size, "cache-control": "no-store" });
        return createReadStream(path).pipe(res);
      }
      return send(404, { error: "no such place" });
    } catch (e) {
      return send(500, { error: e.message });
    }
  };
}

// ─── signal-cli ─────────────────────────────────────────────────────────────

// A JSON-RPC client on the daemon's socket. Notifications go to `heard`.
export function signalClient(sock, heard) {
  return new Promise((resolve, reject) => {
    const s = connect(sock);
    const pending = new Map();
    let next = 0;
    let buf = "";
    s.setEncoding("utf8");
    s.on("connect", () =>
      resolve({
        call(method, params = {}) {
          const id = String(++next);
          s.write(JSON.stringify({ jsonrpc: "2.0", id, method, params }) + "\n");
          return new Promise((ok, fail) => {
            const timer = setTimeout(() => {
              pending.delete(id);
              fail(new Error(`signal-cli did not answer ${method}`));
            }, 60_000);
            pending.set(id, { ok, fail, timer });
          });
        },
      }),
    );
    s.on("error", reject);
    s.on("close", () => {
      // signal-cli's exit ends the gate; this is in case it hangs on.
      setTimeout(() => process.exit(1), 16_000).unref();
    });
    s.on("data", (chunk) => {
      buf += chunk;
      let i;
      while ((i = buf.indexOf("\n")) >= 0) {
        const line = buf.slice(0, i);
        buf = buf.slice(i + 1);
        if (!line.trim()) continue;
        let msg;
        try {
          msg = JSON.parse(line);
        } catch {
          continue;
        }
        const p = msg.id !== undefined && pending.get(String(msg.id));
        if (p) {
          pending.delete(String(msg.id));
          clearTimeout(p.timer);
          msg.error ? p.fail(new Error(msg.error.message || "signal-cli error")) : p.ok(msg.result);
        } else if (msg.method) {
          heard(msg);
        }
      }
    });
  });
}

async function main() {
  const confPath = process.env.NCCD_GATE_CONFIG || join(HOME, ".config/nccd-gate/config.json");
  const conf = JSON.parse(readFileSync(confPath, "utf8"));
  if (!conf.account || !conf.allow?.length) throw new Error(`${confPath} needs "account" and "allow"`);
  const signalCli = process.env.SIGNAL_CLI || join(HOME, ".local/bin/signal-cli");
  const signalData = join(HOME, ".local/share/signal-cli");
  const run = join(process.env.XDG_RUNTIME_DIR || join(HOME, ".local/share/nccd-gate"), "nccd-gate");
  const sock = join(run, "signal.sock");
  mkdirSync(run, { recursive: true, mode: 0o700 });
  chmodSync(run, 0o700);
  rmSync(sock, { force: true });

  const accounts = JSON.parse(readFileSync(join(signalData, "data/accounts.json"), "utf8")).accounts || [];
  const acct = accounts.find((a) => a.number === conf.account);
  if (!acct?.uuid) throw new Error(`signal-cli has no account ${conf.account}`);
  const me = { uuid: acct.uuid, number: acct.number };

  // --no-receive-stdout: the daemon would otherwise print every message of the account to the journal.
  const args = ["-a", conf.account, "daemon", "--socket", sock, "--receive-mode", "on-connection", "--no-receive-stdout", "--ignore-stories"];
  if (conf.dbus !== false) args.push("--dbus");
  const child = spawn(signalCli, args, { stdio: ["ignore", "ignore", "inherit"] });
  let stopping = false;
  child.on("exit", (code) => {
    if (!stopping) console.error(`gate: signal-cli stopped (${code})`);
    process.exit(stopping ? 0 : 1);
  });
  // Stop signal-cli first and wait for it, so its lock is free when the gate starts again.
  for (const sig of ["SIGTERM", "SIGINT"]) {
    process.on(sig, () => {
      stopping = true;
      child.kill("SIGTERM");
      setTimeout(() => process.exit(0), 15_000).unref();
    });
  }
  for (let i = 0; !existsSync(sock); i++) {
    if (i > 240) throw new Error("signal-cli's socket did not appear");
    await new Promise((r) => setTimeout(r, 250));
  }

  const buffer = new Kept({ dir: join(HOME, ".local/share/nccd-gate"), keepMs: (conf.keepDays || 14) * 86_400_000 });
  let gate;
  const early = [];
  const signal = await signalClient(sock, (msg) => (gate ? gate.heard(msg) : early.push(msg)));
  gate = new Gate({ conf, signal, me, buffer });
  await gate.refreshGroups();
  for (const msg of early.splice(0)) gate.heard(msg);
  setInterval(() => gate.refreshGroups().catch((e) => console.error("gate: listGroups:", e.message)), 5 * 60_000);
  setInterval(() => buffer.prune(), 60 * 60_000);

  const nelaLogin = join(HOME, ".config/nccd-gate/nela.json");
  const nela = existsSync(nelaLogin)
    ? new Nela({
        login: JSON.parse(readFileSync(nelaLogin, "utf8")),
        wiki: conf.wiki || "https://wiki.nela.computer",
        forge: conf.forge === undefined ? "https://git.nela.computer" : conf.forge,
        log: (l) => /^(the forge|flow)/.test(l) && console.error(`gate: club login: ${l}`),
      })
    : null;

  const port = conf.port || 7841;
  createServer(handler(gate, { attachments: join(signalData, "attachments"), nela })).listen(port, "127.0.0.1", () => {
    console.log(`gate: ${gate.club.size} club groups, ${buffer.entries.length} kept messages; listening on 127.0.0.1:${port}`);
  });
}

if (process.argv[1] && fileURLToPath(import.meta.url) === process.argv[1]) {
  main().catch((e) => {
    console.error("gate:", e.message);
    process.exit(1);
  });
}
