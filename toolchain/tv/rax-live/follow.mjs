import { execFile, fork } from "node:child_process";
import { setTimeout as delay } from "node:timers/promises";
import { fileURLToPath } from "node:url";
import { promisify } from "node:util";
import WebSocket from "ws";
import { followPlay } from "./live-presence.mjs";
import { signChallenge } from "./live-sign.mjs";
import { checkPublic, markPublic } from "./live-status.mjs";

function launchCamera() {
  // Never switch an operator's camera or include the simulcast destination.
  return fork(new URL("./full-client.mjs", import.meta.url), ["live"], {
    detached: true,
    env: { ...process.env, RAX_TV_FOLLOW: "1", RAX_TV_YOUTUBE: "0" },
  });
}

function stopCamera(child) {
  if (!child.pid || child.exitCode !== null || child.signalCode !== null) return;
  // This process group belongs only to the camera we started.
  try { process.kill(-child.pid, "SIGTERM"); } catch {}
  const force = setTimeout(() => {
    try { process.kill(-child.pid, "SIGKILL"); } catch {}
  }, 5000);
  child.once("exit", () => clearTimeout(force));
}

function relayCheck(...args) {
  return promisify(execFile)(fileURLToPath(new URL("./rax-tv", import.meta.url)), ["check",...args], { timeout: 16000 });
}

export function followStation({
  publish = false,
  clock = () => performance.now(),
  demand = followPlay(),
  preflight = () => relayCheck(),
  check = checkPublic,
  mark = markPublic,
  launch = launchCamera,
  stop = stopCamera,
  gpu = null,
} = {}) {
  let show, ending, releasing;
  const cloud = publish && gpu;
  const seconds = ms => Math.min(86400,Math.max(0, Math.floor(ms / 1000)));
  function meter(current, now) {
    const result = { elapsed:seconds(now - current.at) };
    if (current.paidAt != null) result.billed = seconds(now - current.paidAt);
    return result;
  }
  function release(old) {
    const pending = releasing = { at:clock(), paidAt:old.paidAt, phase:"releasing" };
    old.cancel.abort();
    // Creation may have reached the provider even if the response was lost.
    // Wait for it to settle before reconciling this specific machine.
    pending.done = old.acquiring.catch(() => {}).then(() => gpu.release()).then(() => {
      if (releasing === pending) releasing = null;
    }, () => {
      pending.phase = "cleanup";
      console.error("GPU removal not confirmed. Run rax-tv "+(gpu.cleanup || "gpu-cleanup")+" on this operator.");
    });
  }
  function finish(verify = true) {
    const old = show;
    show = null;
    if (old?.child) {
      if (cloud) old.child.stop();
      else stop(old.child);
      void mark(false).catch(() => {});
      if (verify && old.feeding != null && !old.closed) {
        const now = clock();
        ending = { phase: "checking-end", next: now + 3000, until: now + 120000 };
      }
    }
    if (old?.acquiring) release(old);
  }

  // Disconnecting the encoder may leave LIVE Producer on air. Verify that
  // independently, without ever sending a stop to someone else's stream.
  async function checkEnd(current) {
    current.next = Infinity;
    const stillLive = await check().catch(() => null);
    if (ending !== current) return;
    if (stillLive === false) { ending = null; return; }
    current.phase = stillLive === true ? "still-live" : "check-end";
    current.next = clock() + 15000;
  }

  async function start(current) {
    try {
      await preflight();
      if (show !== current) return;
      const busy = await check();
      if (show !== current) return;
      if (busy !== false) return demand.block("busy");
      if (!demand.active || !demand.present(clock())) return demand.block("ended");
      if (cloud) {
        current.cancel = new AbortController();
        current.acquiring = Promise.resolve().then(() => gpu.acquire({
          signal: current.cancel.signal,
          stage(phase) {
            if (show !== current) return;
            if (phase === "ordering") current.paidAt = clock();
            current.phase = phase;
          },
        }));
        await current.acquiring;
        if (show !== current) return;
        // A manual show may have started during the cold boot.
        await preflight();
        if (show !== current) return;
        const occupied = await check();
        if (show !== current) return;
        if (occupied !== false) return demand.block("busy");
        if (!demand.active || !demand.present(clock())) return demand.block("ended");
        current.phase = "camera";
      }
      const child = current.child = cloud ? gpu.launch() : launch();
      child.on("message", msg => {
        if (show !== current) return;
        if (cloud && msg?.type === "encoding" && current.feeding == null) current.phase = "encoding";
        if (msg?.type === "feeding" && current.feeding == null) {
          current.feeding = clock();
          current.phase = "checking";
        }
        if (msg?.type === "chat") current.chat = msg.state;
        if (msg?.type === "quality") current.quality = {at:clock(),fps:msg.fps,audio:msg.audio};
      });
      const failed = () => { if (show === current) demand.block("error"); };
      child.once("exit", failed);
      child.on("error", failed);
      update();
    } catch (e) {
      if (show === current) demand.block(e?.code === "GPU_UNAVAILABLE" ? "unavailable" :
        e?.code === "GPU_CLEANUP" ? "cleanup" : "error");
    }
  }

  async function checkRoom(current) {
    current.checking = true;
    const visible = await check().catch(() => null);
    if (show !== current) return;
    current.checking = false;
    current.next = clock() + 15000;
    if (visible === true) {
      current.confirmed = clock();
      current.phase = "live";
      void mark(true).catch(() => {});
    } else if (visible === false) {
      // An ended public room is a stop, even if the artist is still playing.
      if (current.confirmed !== null) { current.closed = true; demand.block("ended"); }
      else current.phase = "center";
    } else {
      current.phase = "unknown";
      void mark(false).catch(() => {});
    }
    update();
  }

  function update() {
    const now = clock();
    const action = releasing ? null : demand.step(now);
    if (action === "stop") finish();
    if (action === "start" && publish) {
      ending = null;
      show = { phase: "starting", at: now, next: 0, confirmed: null, chat: "off" };
      void start(show);
    }
    if (!show) {
      if (ending) {
        if (now >= ending.until) ending.phase = "check-end";
        else if (now >= ending.next) void checkEnd(ending);
        if (!releasing || ending.phase === "still-live") return { phase: ending.phase, chat: "off" };
      }
      if (releasing) return { phase:releasing.phase, chat:"off", gpu:meter(releasing,now) };
      const remaining = cloud ? demand.startIn(now) : null;
      if (remaining !== null) return { phase:"arming", chat:"off", gpu:{elapsed:0, remaining:Math.ceil(remaining/1000)} };
      const test = demand.active ? "test-playing" : "test";
      return { phase: !publish && demand.phase === "armed" ? test : demand.phase, chat: "off" };
    }

    // Do not send an unattended preview indefinitely or keep stale LIVE data.
    const starting = show.feeding == null;
    if (now - (show.confirmed ?? show.feeding ?? show.at) >= (cloud && starting ? 360000 : 120000)) {
      demand.block("error");
      return update();
    }
    if (!starting && !show.checking && now >= show.next) void checkRoom(show);
    if (show.phase === "live" && now - show.confirmed > 35000) show.phase = "unknown";
    const present = demand.present(now);
    const live = present && show.phase === "live";
    if (show.child?.connected) {
      const owner = show;
      try {
        show.child.send({ type: "lease", present, live }, err => {
          if (err && show === owner) demand.block("error");
        });
      } catch { demand.block("error"); }
    }
    const status = { phase: present ? show.phase : "ending", chat: live ? show.chat : "off" };
    if (!starting && present && show.quality && now - show.quality.at < 8000) {
      status.quality = {fps:show.quality.fps,audio:show.quality.audio};
    }
    if (cloud) {
      status.gpu = meter(show,now);
      if (!present) status.gpu.remaining = Math.ceil(demand.stopIn(now) / 1000);
      else if (show.phase === "center" || show.phase === "unknown") {
        status.gpu.remaining = Math.ceil((120000 - (now - (show.confirmed ?? show.feeding))) / 1000);
      }
    }
    return status;
  }

  return {
    update,
    receive(data) {
      if (data?.type === "tv-presence" && typeof data.playing === "boolean")
        demand.sample(data.playing, clock());
      else if (data?.type === "tv-mode" && typeof data.enabled === "boolean")
        demand.mode(data.enabled, clock());
      return update();
    },
    async close() {
      demand.mode(false, clock()); ending = null; finish(false);
      await releasing?.done;
      if (releasing) throw Error("Check GPU cleanup on this operator");
    },
  };
}

const stationUrl = "wss://aesthetic.computer/rax/tv";

// A read-only route check. Do not sign, reserve the station, receive
// player activity, start a camera or rent a GPU during this check.
export function stationRoute(url=stationUrl) {
  return new Promise(resolve=>{
    const socket = new WebSocket(url,{handshakeTimeout:6000,maxPayload:1024});
    const timeout = setTimeout(()=>finish(false),8000);
    function finish(ready,http) {
      clearTimeout(timeout);
      resolve({ready,...(http ? {http} : {})});
      if (socket.readyState===WebSocket.OPEN || socket.readyState===WebSocket.CONNECTING) socket.terminate();
    }
    socket.once("message",raw=>{
      let data;
      try {data=JSON.parse(raw);} catch {}
      finish(data?.type==="tv-challenge" && /^[a-f0-9]{48}$/.test(data.nonce));
    });
    socket.once("unexpected-response",(_,response)=>{response.resume();finish(false,response.statusCode);});
    socket.once("error",()=>finish(false));
    socket.once("close",()=>finish(false));
  });
}

// The same authenticated, low-bandwidth socket works from Jastow or a GPU VM.
// The web page never receives an ingest URL, SSH access or a TikTok session.
export function connectStation(station, {
  url = stationUrl, sign = signChallenge, source,
} = {}) {
  const socket = new WebSocket(url, { handshakeTimeout: 8000, maxPayload: 1024 });
  let challenged = false, signed = false;
  const timeout = setTimeout(() => socket.terminate(), 20000);
  function send(data) {
    if (socket.readyState === WebSocket.OPEN) socket.send(JSON.stringify(data));
  }
  socket.on("message", async raw => {
    try {
      const data = JSON.parse(raw);
      if (!challenged && data.type === "tv-challenge") {
        challenged = true;
        const proof = await sign(data.nonce, "tv-control");
        send({ type: "tv-auth", proof, source });
        signed = true;
      } else if (signed && ["tv-presence", "tv-mode"].includes(data.type)) {
        if (data.type === "tv-presence") socket.linked = true;
        timeout.refresh();
        send({ type: "tv-status", ...station.receive(data) });
      }
    } catch { socket.terminate(); }
  });
  socket.on("error", () => socket.terminate());
  socket.on("close", () => { socket.linked = false; clearTimeout(timeout); });
  return socket;
}

if (import.meta.main && process.argv.length===3 && process.argv[2]==="--check") {
  const result=await stationRoute();
  console.log(JSON.stringify(result));
  if (!result.ready) process.exitCode=1;
} else if (import.meta.main) {
  const args = process.argv.slice(2);
  const rtx = args.length === 2 && args[0] === "--rtx" && args[1] === "--publish";
  const remote = args.length === 2 && args[0] === "--remote" && args[1] === "--publish";
  const publish = rtx || remote || (args.length === 1 && args[0] === "--publish");
  if (!publish && args.length) throw Error("Use follow, follow --publish or follow [--remote | --rtx] --publish");
  const gpu = remote ? (await import("./gpu-presence.mjs")).remoteGpu() :
    rtx ? (await import("./gpu.mjs")).createGpu() : null;
  const station = followStation({ publish, gpu, preflight: gpu ? () => relayCheck("--rtx") : undefined });
  let stopped = false, socket, last, closing;
  const timer = setInterval(() => {
    const state = station.update();
    const { phase, chat } = socket?.linked ? state : { phase: "no link", chat: "off" };
    if (last !== phase + chat) {
      last = phase + chat;
      console.log("Rax TV", phase, "chat", chat);
    }
  }, 1000);
  const stop = () => {
    if (stopped) return;
    stopped = true;
    clearInterval(timer);
    closing = station.close().catch(() => { process.exitCode = 1; });
    socket?.terminate();
  };
  process.once("SIGINT", stop);
  process.once("SIGTERM", stop);
  while (!stopped) {
    socket = connectStation(station);
    await new Promise(resolve => socket.once("close", resolve));
    if (!stopped) await delay(4000);
  }
  await closing;
}
