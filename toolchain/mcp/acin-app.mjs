#!/usr/bin/env node
// acin-app.mjs — claude in to the native Aesthetic Computer app.
//
// The Mac app (apple/aesthetic.computer, ContentView.swift `ClaudeIn`) takes
// three verbs from an agent: where it is (`info`), a line of JavaScript run
// in its page (`eval`), a picture of it (`shot`). There are two ways to it.
//
// The door: the app listens on its own loopback. The port and the secret a
// request must carry are in a card (mode 600) on the Mac the app runs on:
// ~/.ac-claude-in.json, or for the Mac App Store build, which may not write
// outside its container, ~/Library/Containers/aesthetic.computer/Data/
// .ac-claude-in.json. Both are tried and the one whose port answers is used.
// For another Mac the request is made there, over ssh, so the secret never
// leaves that machine and nothing is forwarded. Needs no server of AC's.
//
// The relay (2026-12-06): where there is no way to the app's Mac, the app
// holds a socket out to AC's session server (session-server/agent-door.mjs)
// and an ask goes through it. The server joins an ask only to an app signed
// in as the same user as this Mac's ~/.ac-token, and the app runs it only if
// it is signed with the app's relay key (Agents › Copy Relay Key in the app,
// kept here in AC_DOOR_KEY or ~/.ac-door-key, mode 600: a line `key`, or
// `key name` for more than one app). Off in the app until its owner turns
// it on.
//
//   node toolchain/mcp/acin-app.mjs [--machine blueberry] info
//   node toolchain/mcp/acin-app.mjs [--machine blueberry] eval 'return location.href'
//   node toolchain/mcp/acin-app.mjs [--machine blueberry] shot out.png
//   node toolchain/mcp/acin-app.mjs --relay [--to blueberry] eval 'return location.href'

import { execFile } from "node:child_process";
import { readFile, writeFile } from "node:fs/promises";
import { createHmac } from "node:crypto";
import { homedir } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

const PATHS = { info: ["GET", "/info"], eval: ["POST", "/eval"], shot: ["GET", "/shot"] };
const CARDS = [".ac-claude-in.json", "Library/Containers/aesthetic.computer/Data/.ac-claude-in.json"];
const RELAY = process.env.AC_DOOR_RELAY || "wss://session-server.aesthetic.computer/agent-door";
const KEY_FILE = join(homedir(), ".ac-door-key");
const NO_DOOR = "no door: the app is not running here, its door is off (Agents menu), or it is older than Claude in";
// Run where the app is: find the card whose door answers (a card outlives
// its app, and both builds may have left one), make the one request, print
// the answer. /hello is 200 from an app that has it, 404 from an older one
// and 503 from one with no window open; in each the port is the app's and
// the secret is right.
const KNOCK = `
body=$(mktemp) || exit 1; trap 'rm -f "$body"' EXIT; cat > "$body"
port=""
for card in ${CARDS.map((c) => `"$HOME/${c}"`).join(" ")}; do
  p=$(plutil -extract port raw -o - "$card" 2>/dev/null) && s=$(plutil -extract secret raw -o - "$card" 2>/dev/null) || continue
  case "$p" in ''|*[!0-9]*) continue;; esac
  case $(curl -s -o /dev/null -w '%{http_code}' --max-time 3 -H "Authorization: Bearer $s" "http://127.0.0.1:$p/hello") in
    200|404|503) port=$p; secret=$s; break;; # (503: the door is this app's but it has no window; the ask itself says "no page")
  esac
done
[ -n "$port" ] || { echo '{"ok":false,"error":"${NO_DOOR}"}'; exit 0; }
if [ "$1" = POST ]; then
  curl -s --max-time 20 -X POST --data-binary @"$body" -H "Authorization: Bearer $secret" "http://127.0.0.1:$port$2"
else
  curl -s --max-time 20 -H "Authorization: Bearer $secret" "http://127.0.0.1:$port$2"
fi
`;
const quote = (text) => `'${String(text).replace(/'/g, `'\\''`)}'`;

function run(machine, method, path, body) {
  const local = !machine || machine === "local";
  if (!local && !/^[a-z0-9][a-z0-9._-]{0,62}$/i.test(machine)) throw new Error("Invalid machine");
  const [command, args] = local
    ? ["bash", ["-c", KNOCK, "knock", method, path]]
    : ["ssh", ["-o", "ConnectTimeout=8", "-o", "BatchMode=yes", machine, `bash -c ${quote(KNOCK)} knock ${method} ${path}`]];
  return new Promise((resolve, reject) => {
    const child = execFile(command, args, { encoding: "buffer", maxBuffer: 64 << 20, timeout: 40000 }, (error, stdout) =>
      error && !stdout.length ? reject(new Error(`could not reach the app${local ? "" : ` on ${machine}`}: ${error.message.split("\n")[0]}`)) : resolve(stdout));
    child.stdin.end(body || "");
  });
}

// What the app checks before it runs a relayed ask: an HMAC-SHA256, keyed
// with the relay key as its owner copied it, over the verb, the time and
// the JavaScript. (ContentView.swift `ClaudeIn.signed` is the other half.)
export const sign = (key, verb, at, js = "") =>
  createHmac("sha256", key).update(`${verb}\n${at}\n${js}`).digest("hex");

// → { key, name } pairs from AC_DOOR_KEY, then ~/.ac-door-key (`key`, or `key name` a line).
export function parseKeys(text) {
  return String(text || "").split("\n").map((line) => line.trim().match(/^([0-9a-f]{64})(?:\s+(.+))?$/i))
    .filter(Boolean).map(([, key, name]) => ({ key: key.toLowerCase(), name: name?.trim() || null }));
}
async function relayKeys() {
  const file = await readFile(KEY_FILE, "utf8").catch(() => "");
  return parseKeys(`${process.env.AC_DOOR_KEY || ""}\n${file}`);
}

// Which of the user's apps on the relay an ask is for, and the key to sign
// it with. `to` is an app's name (its Mac's) or its id; left out, the only
// app there. A key with a name is that app's; one without is any app's.
export function pick(apps, keys, to) {
  const wanted = to ? apps.filter((a) => a.id === to || a.name.toLowerCase() === String(to).toLowerCase()) : apps;
  if (!apps.length) throw new Error("none of your apps is on the relay: turn it on in the app (Agents › Relay through Aesthetic Computer), signed in as you");
  if (wanted.length !== 1) {
    throw new Error(`${to ? `no one app is "${to}"` : "more than one app is on the relay"}: say which with to (${apps.map((a) => a.name).join(", ")})`);
  }
  const [app] = wanted;
  const held = keys.find((k) => k.name?.toLowerCase() === app.name.toLowerCase()) || keys.find((k) => !k.name);
  if (!held) throw new Error(`no relay key for ${app.name}: copy it in the app (Agents › Copy Relay Key) into AC_DOOR_KEY or ~/.ac-door-key`);
  return { app, key: held.key };
}

// One ask through AC's session server. → the app's answer, as the door gives it.
export async function relayDoor({ action, js = "", to, token, keys, server = RELAY, now = Date.now, Socket = WebSocket } = {}) {
  keys ||= await relayKeys();
  if (!keys.length) throw new Error("no relay key: copy it in the app (Agents › Copy Relay Key) into AC_DOOR_KEY or ~/.ac-door-key");
  token ||= (await (await import("./ac-token.mjs")).loadTokens()).access_token;
  return new Promise((resolve, reject) => {
    const socket = new Socket(server);
    const end = (fn, value) => { clearTimeout(timer); try { socket.close(); } catch { /* gone */ } fn(value); };
    const timer = setTimeout(() => end(reject, new Error("the relay did not answer within 40s")), 40000);
    socket.onerror = () => end(reject, new Error("could not reach the relay"));
    socket.onclose = () => end(reject, new Error("the relay closed"));
    socket.onmessage = (event) => {
      let message;
      try { message = JSON.parse(event.data); } catch { return; }
      const said = message.content || {};
      // The token goes only to a server that has said it is the relay: one without the route would treat this socket as a game's and pass the frame on.
      if (message.type === "door:welcome") return socket.send(JSON.stringify({ type: "door:hello", content: { role: "agent", token } }));
      if (message.type === "door:error") {
        return end(reject, new Error(said.message === "Unauthorized" ? "the relay refused ~/.ac-token: run ac-login" : `relay: ${said.message}`));
      }
      if (message.type === "door:ready") {
        try {
          const { app, key } = pick(said.apps || [], keys, to);
          const at = now();
          socket.send(JSON.stringify({ type: "door:ask", content: { id: 1, to: app.id, verb: action, js, at, mac: sign(key, action, at, js) } }));
        } catch (error) { end(reject, error); }
      }
      if (message.type !== "door:answer") return;
      const { id, png, ...answer } = said;
      // (What `info` says rides in value through the relay; laid flat here it reads as the door's does.)
      const flat = action === "info" && answer.ok && answer.value && typeof answer.value === "object" ? answer.value : answer;
      end(resolve, typeof png === "string" ? { ok: true, png: Buffer.from(png, "base64") } : flat);
    };
  });
}

// → the app's answer: an object, or for a shot { ok, png: Buffer }. By the
// door; by the relay when asked (`relay`, or `to`), or when this Mac has no
// door that answers and holds a relay key.
export async function appDoor({ machine, action, js, relay, to } = {}) {
  const route = PATHS[action];
  if (!route) throw new Error("action is info, eval or shot");
  if (action === "eval" && !String(js || "").trim()) throw new Error("eval needs js: the inside of an async function, with a return");
  const ask = { action, js: action === "eval" ? String(js) : "", to };
  if (relay || to) return relayDoor(ask);
  const out = await run(machine, ...route, ask.js);
  if (action === "shot" && out.subarray(0, 4).toString("latin1") === "\x89PNG") return { ok: true, png: out };
  let said;
  try { said = JSON.parse(out.toString("utf8")); } catch { said = { ok: false, error: out.toString("utf8").slice(0, 200) || "no answer: the app is not listening" }; }
  const local = !machine || machine === "local";
  if (local && said.error === NO_DOOR && (await relayKeys()).length) return relayDoor(ask);
  return said;
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const args = process.argv.slice(2);
  const flag = (name) => { const at = args.indexOf(name); return at >= 0 ? args.splice(at, 2)[1] : null; };
  const machine = flag("--machine"), to = flag("--to");
  const relay = args.includes("--relay") && !!args.splice(args.indexOf("--relay"), 1);
  const [action, rest] = args;
  try {
    const said = await appDoor({ machine, action, js: rest, relay, to });
    if (said.png) { await writeFile(rest || "app.png", said.png); console.log(rest || "app.png"); }
    else console.log(JSON.stringify(said, null, 2));
    process.exit(said.ok ? 0 : 1);
  } catch (e) { console.error(e.message); process.exit(2); }
}
