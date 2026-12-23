// Runs on Jasellite for one bounded broadcast. The GPU only sees the
// public spectator code. Camera proofs and TikTok ingest stay on the relay.
import { spawn } from "node:child_process";
import { once } from "node:events";
import { writeFileSync, renameSync } from "node:fs";
import { isIPv4 } from "node:net";
import { homedir } from "node:os";
import { join } from "node:path";
import { createInterface } from "node:readline";
import { setTimeout as wait } from "node:timers/promises";
import { createGpu } from "./gpu.mjs";
import { bridgeCamera } from "./gpu-camera.mjs";
import { listenPublic } from "./live-chat.mjs";
import { studioSession, untilCut } from "./studio.mjs";

// Three states, one way. A broken control pipe must never turn a presence
// show into a timed one. No commands, identity or media traverse the pipe.
export function presenceLease(input,now=()=>performance.now()) {
  const lines = createInterface({input});
  const end = new AbortController(), first = Promise.withResolvers();
  let state, at = -Infinity;
  const close = () => {
    end.abort();
    first.resolve(false);
    lines.close();
  };
  lines.on("line",line=>{
    if (!["away","playing","live"].includes(line)) return close();
    at=now();
    state=line;
    first.resolve(true);
  });
  lines.once("close",close);
  input.once("error",close);
  return {
    signal:end.signal, close,
    async start() {
      if (!await Promise.race([first.promise,wait(30000,false,{ref:false})]) || !this.current().present)
        throw Error("Missing player lease");
    },
    current() {
      const age=now()-at;
      const present=!end.signal.aborted && age<4000 && state!=="away";
      return {present,live:present && state==="live",lost:end.signal.aborted || age>=8000};
    },
  };
}

// Keep this switch on Jasellite. A studio handoff must never fall back
// to the ordinary single-channel relay if its directory or intent is gone.
export function relayCommand(directory, studio) {
  const session = studioSession(studio);
  const dest = session ? join(homedir(),session.directory.slice(2)) : "";
  return ["-c", `
    for i in {1..150}; do
      if [[ -f "$1/go" ]] && ! pgrep -f '^[.]venv/bin/python relay[.]py live' >/dev/null; then
        ${session ? `cd "$2" || exit 1
        [[ ! -L "$2" && -f saved-inputs && -f tiktok.go && ! -e stop ]] || exit 1
        exec "$1/.venv/bin/python" -B studio.py live --dual` :
      "exec .venv/bin/python -B relay.py live confirm"}
      fi
      sleep .1
    done
    exit 1
  `, "handoff", directory, dest];
}

export async function runShow({id, address, key, until, directory, control, studio}) {
  const session = studioSession(studio);
  const manual = !!session && until===untilCut;
  if (session && control) throw Error("Conflicting camera modes");
  if (!Number.isSafeInteger(id) || id < 1 || !isIPv4(address) || !/^[1-9]\d+$/.test(key) ||
      (!manual && (!Number.isSafeInteger(until) || until <= Date.now() || until > Date.now()+7200_000)) ||
      process.env.RAX_TV_ON_RELAY !== "1") throw Error("Invalid camera lease");
  const file = name => directory + "/" + name;
  const limit = AbortSignal.timeout(manual ? 360000 : Math.min(until-Date.now(), 360000));
  const signal = control ? AbortSignal.any([limit,control.signal]) : limit;
  function phase(value) {
    writeFileSync(file("next"), value+"\n", {mode:0o600});
    renameSync(file("next"), file("phase"));
    console.log(value);
  }
  const gpu = createGpu({
    auth:async () => ({key, identity:file("identity")}),
    lease:{create:async () => ({id,address}), release:async () => {}},
    bridge:source => bridgeCamera(source,{
      studio:!!session,
      // Sign the spectator challenge at warmup. The camera holds its proof
      // until the relay acknowledges video. Only the relay waits on "go".
      relay() {
        // Reaching here requires a working renderer, audio, encoder and
        // valid FLV header. Keep the old source on air until this point.
        if (control) {
          if (!control.current().present) throw Error("Player left during setup");
          writeFileSync(file("go"),"",{flag:"wx",mode:0o600});
        }
        phase("ready");
        return spawn("bash",relayCommand(directory,studio),{stdio:["pipe","pipe","ignore"]});
      },
    }),
  });
  const readChat = !session && process.env.RAX_TV_CHAT !== "off";
  let camera, reader, pulse, deadline, feeding = false, chat = readChat ? "waiting" : "off";
  function health() {
    try {
      writeFileSync(file("reader-next"), JSON.stringify({state:chat,at:Date.now(),quality}), {mode:0o600});
      renameSync(file("reader-next"), file("reader-status"));
    } catch { /* losing a status sample must not stop the encoder */ }
  }
  let quality;
  try {
    phase("connecting");
    await gpu.acquire({signal,stage:phase});
    phase("camera");
    // The operator rechecks player presence and room occupancy here.
    if (control) await control.start();
    camera = gpu.launch({relayChat:readChat, density:process.env.RAX_TV_DENSITY,studio:!!session,manual,
      unattended:!session && !control && process.env.RAX_TV_UNATTENDED === "1"});
    const sample = () => {
      const lease = control?.current() ?? {present:true,live:true};
      if (lease.lost) return camera.stop();
      const live = feeding && lease.live;
      camera.send({type:"lease",present:lease.present,live});
      if (live && readChat && !reader) reader = listenPublic(camera.comment, state => {
        chat = state;
        console.log("Chat",state);
        health();
      });
    };
    camera.on("message", m => {
      if (m.type === "feeding" && !feeding) {
        feeding = true;
        phase("live");
        sample();
      }
      if (m.type === "quality") {
        quality={fps:m.fps,audio:m.audio,at:Date.now()};
        console.log("Camera",m.fps,"fps audio",m.audio);
        health();
      }
      if (m.type === "receipt") console.log("Origin",m.kind);
      if (m.type === "fault") console.log("Camera fault",m.reason);
    });
    const done = once(camera,"exit");
    control?.signal.addEventListener("abort",()=>camera.stop(),{once:true});
    sample();
    pulse = setInterval(sample,750);
    if (!manual) deadline = setTimeout(() => camera.stop(),Math.max(0,until-Date.now()));
    const [code] = await done;
    if (code || !feeding) throw Error("Camera lost");
    phase("ended");
  } catch (error) {
    phase("failed");
    // Keep diagnostics local to the operator. Never put subprocess output
    // or command arguments on the public stream.
    if (error.stderr) writeFileSync(file("setup-error"),error.stderr,{mode:0o600});
    throw Error("Remote camera failed");
  } finally {
    clearInterval(pulse);
    clearTimeout(deadline);
    control?.close();
    camera?.stop();
    await reader?.close();
    await gpu.release();
  }
}

if (import.meta.main) {
  const [id,address,key,until,mode,studio] = process.argv.slice(2);
  if (!(process.argv.length===6 || (mode==="--presence" && process.argv.length===7) ||
      (mode==="--studio" && process.argv.length===8 && studioSession(studio))))
    throw Error("Invalid camera mode");
  await runShow({id:Number(id),address,key,until:until===untilCut ? untilCut : Number(until),directory:import.meta.dirname,
    studio,control:mode==="--presence" ? presenceLease(process.stdin) : null});
}
