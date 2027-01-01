// 🎚️ The switch the game pulls. It stays connected to the Rax station between
// shows and turns one signed-in owner request into one rax-control request:
// which channels, for how long, or off. It holds no account and starts
// nothing itself. On the relay, rax-control forwards to the operator seat.
import { spawn } from "node:child_process";
import { homedir } from "node:os";
import { join } from "node:path";
import { setTimeout as delay } from "node:timers/promises";
import WebSocket from "ws";
import { signChallenge } from "./live-sign.mjs";

const primary = ["tiktok","youtube","twitch"];
const same = (a,b) => a.length === b.length && b.every(name => a.includes(name));

// The game names channels. The operator has three shows it can put on.
export function switchRequest(show) {
  const { action, channels, minutes } = show ?? {};
  if (action === "connect") return null; // a sign-in is traded here, not at the operator
  if (!["on","off","status","check"].includes(action)) return null;
  const request = { target:"live", action };
  if (action === "off" || action === "status") return request;
  if (!Array.isArray(channels)) return null;
  if (action === "on") Object.assign(request, { minutes, rentGpu:true });
  if (same(channels,["tiktok"])) return { ...request, only:"tiktok" };
  if (same(channels,primary)) return { ...request, instagram:false };
  if (same(channels,[...primary,"instagram"])) return request;
  return null;
}

// Only a state, a reason, the channels and the time left go back to the game.
export function switchResult(id, show, result, now = Date.now()) {
  const reply = { type:"tv-show-result", id, ok:result?.ok === true };
  const states = ["ready","accepted","running","starting-or-stopping","recovery-pending","off","connected"];
  if (states.includes(result?.state)) reply.state = result.state;
  if (typeof result?.error === "string" && /^[a-z0-9-]{1,48}$/.test(result.error)) reply.error = result.error;
  else if (!reply.ok && !reply.state) reply.error = "request-failed-check-status";
  const named = result?.only === "tiktok" ? ["tiktok"] :
    result?.channels && typeof result.channels === "object" ? Object.keys(result.channels) :
    // The operator's status lists each output this show sends to.
    reply.state === "running" ? ["tiktok","youtube","twitch","instagram"].filter(name =>
      Object.hasOwn(result.operator?.relay ?? {}, name)) : show.channels;
  if (Array.isArray(named) && reply.state && reply.state !== "off") reply.channels = named;
  const until = Date.parse(result?.remote?.until ?? result?.operator?.until ?? "");
  if (reply.state === "running" && Number.isFinite(until))
    reply.left = Math.min(7500, Math.max(0, Math.ceil((until - now) / 1000)));
  return reply;
}

// One JSON object in, one out. No request field reaches a command line.
function control(request) {
  return new Promise(resolve => {
    // Signing here reads the relay's key. The operator below runs as it
    // does from a terminal, whether it forwards to a seat or is the seat.
    const { RAX_TV_ON_RELAY, ...env } = process.env;
    const child = spawn(join(homedir(), ".local/bin/rax-control"), ["api"], { env, stdio:["pipe","pipe","ignore"] });
    let out = "";
    const timer = setTimeout(() => child.kill("SIGTERM"), 740000);
    child.stdout.on("data", chunk => { if (out.length < 262144) out += chunk; });
    child.stdin.on("error", () => {});
    child.on("error", () => resolve({ ok:false, error:"switch-unavailable" }));
    child.on("close", () => {
      clearTimeout(timer);
      try { resolve(JSON.parse(out)); } catch { resolve({ ok:false, error:"request-failed-check-status" }); }
    });
    child.stdin.end(JSON.stringify(request) + "\n");
  });
}

// A channel's sign-in code is traded on this machine, beside the app's secret.
function connectChannel(show) {
  return new Promise(resolve => {
    const child = spawn(process.execPath, [join(import.meta.dirname, "studio-instagram-connect.mjs")],
      { stdio:["pipe","pipe","ignore"] });
    let out = "";
    const timer = setTimeout(() => child.kill("SIGTERM"), 60000);
    child.stdout.on("data", chunk => { if (out.length < 4096) out += chunk; });
    child.stdin.on("error", () => {});
    child.on("error", () => resolve({ ok:false, error:"connect-failed" }));
    child.on("close", () => {
      clearTimeout(timer);
      try { resolve(JSON.parse(out)); } catch { resolve({ ok:false, error:"connect-failed" }); }
    });
    child.stdin.end(JSON.stringify({ code:show.code, page:show.page }) + "\n");
  });
}

export function connectSwitch({ url = "wss://aesthetic.computer/rax/tv", sign = signChallenge, run = control,
  connect = connectChannel, log = console.log } = {}) {
  const socket = new WebSocket(url, { handshakeTimeout:8000, maxPayload:2048 });
  let challenged = false, ready = false, busy = false;
  const send = data => { if (socket.readyState === WebSocket.OPEN) socket.send(JSON.stringify(data)); };
  const beat = setInterval(() => { if (ready) send({ type:"tv-switch" }); }, 5000);
  socket.on("message", async raw => {
    try {
      const data = JSON.parse(raw);
      if (!challenged && data.type === "tv-challenge") {
        challenged = true;
        send({ type:"tv-auth", proof:await sign(data.nonce, "tv-control"), source:"switch" });
      } else if (challenged && data.type === "tv-switch") {
        if (!ready) log("Rax switch linked");
        ready = true;
      } else if (ready && data.type === "tv-show" && Number.isInteger(data.id)) {
        if (data.action === "connect") {
          if (busy) return send({ type:"tv-show-result", id:data.id, ok:false, error:"busy" });
          busy = true;
          log("Rax switch connect", data.channel);
          const result = await connect(data).finally(() => { busy = false; });
          log("Rax switch connect", result?.ok ? "connected" : result?.error ?? "failed");
          return send(switchResult(data.id, data, result));
        }
        const request = switchRequest(data);
        if (!request) return send({ type:"tv-show-result", id:data.id, ok:false, error:"unsupported-channels" });
        if (busy) return send({ type:"tv-show-result", id:data.id, ok:false, error:"busy" });
        busy = true;
        log("Rax switch", request.action, (data.channels || []).join(" "), request.minutes ?? "");
        const result = await run(request).finally(() => { busy = false; });
        log("Rax switch", request.action, result?.ok ? result.state ?? "ok" : result?.error ?? "failed");
        send(switchResult(data.id, data, result));
      }
    } catch { socket.terminate(); }
  });
  socket.on("error", () => socket.terminate());
  socket.on("close", () => clearInterval(beat));
  return socket;
}

if (import.meta.main) {
  let stopped = false, socket;
  const stop = () => { stopped = true; socket?.terminate(); };
  process.once("SIGINT", stop);
  process.once("SIGTERM", stop);
  while (!stopped) {
    socket = connectSwitch();
    await new Promise(resolve => socket.once("close", resolve));
    // A request in flight finishes at the seat. Ask for status after relinking.
    if (!stopped) await delay(8000);
  }
}
