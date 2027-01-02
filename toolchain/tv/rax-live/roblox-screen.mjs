#!/usr/bin/env node
// Films the Roblox app's own window on this Mac, for when Web Play will not
// let the camera in (roblox-camera.mjs). The middle 9:16 column of the window
// becomes the same 720 × 1280 H.264 and stereo AAC in FLV as the other cameras.
//
//   node roblox-screen.mjs preview 10 /abs/out.flv   a private recording
//   node roblox-screen.mjs live 180                  on air: piped to the relay on jasellite (relay.py live)
//
// The sound is silence unless RAX_TV_SCREEN_SOUND names an input (for example
// "BlackHole 2ch", with the Mac's output sent through it).
import { spawn, execFileSync } from "node:child_process";
import { once } from "node:events";
import { fileURLToPath } from "node:url";

export const VIEW = { width: 720, height: 1280 }, FPS = 30, BAR = 32; // BAR: the window's title bar, in points

// The window's points on a screen `scale` pixels to the point → the crop, in pixels, of its middle 9:16 column.
export function column([x, y, w, h], scale = 2, bar = BAR) {
  const tall = h - bar, wide = Math.min(w, tall * VIEW.width / VIEW.height);
  const even = n => Math.floor(n * scale / 2) * 2;
  return { w: even(wide), h: even(wide * VIEW.height / VIEW.width), x: even(x + (w - wide) / 2), y: even(y + bar + (tall - wide * VIEW.height / VIEW.width) / 2) };
}

function windowBox() {
  const out = execFileSync("osascript", ["-e", 'tell application "System Events" to tell process "RobloxPlayer" to get {position, size} of window 1'], { encoding: "utf8" });
  const box = out.split(",").map(Number);
  if (box.length !== 4 || box.some(n => !Number.isFinite(n))) throw Error("The Roblox window was not found");
  return box;
}

function screenIndex() {
  const list = spawn("ffmpeg", ["-hide_banner", "-f", "avfoundation", "-list_devices", "true", "-i", ""], { stdio: ["ignore", "ignore", "pipe"] });
  return new Promise(done => { let text = ""; list.stderr.on("data", d => text += d); list.on("exit", () => done(text.match(/\[(\d+)\] Capture screen 0/)?.[1])); });
}

async function film(seconds, out) {
  const sink = typeof out === "string" ? null : out;
  const crop = column(windowBox()), screen = await screenIndex();
  if (!screen) throw Error("No screen to capture");
  const sound = process.env.RAX_TV_SCREEN_SOUND;
  const encoder = spawn("ffmpeg", [
    "-hide_banner", "-loglevel", "error", "-nostdin", "-y",
    "-f", "avfoundation", "-framerate", String(FPS), "-capture_cursor", "0", "-i", `${screen}:${sound || "none"}`,
    ...(sound ? [] : ["-f", "lavfi", "-i", "anullsrc=r=48000:cl=stereo"]),
    "-t", String(seconds), "-map", "0:v", "-map", sound ? "0:a" : "1:a",
    "-vf", `crop=${crop.w}:${crop.h}:${crop.x}:${crop.y},scale=${VIEW.width}:${VIEW.height},setsar=1,fps=${FPS}`,
    "-c:v", "h264_videotoolbox", "-realtime", "1", "-pix_fmt", "yuv420p", "-g", String(FPS * 2),
    "-b:v", "4500k", "-maxrate", "5000k", "-bufsize", "9000k", "-c:a", "aac", "-b:a", "192k", "-ar", "48000",
    "-f", "flv", "-flvflags", "no_duration_filesize", sink ? "pipe:1" : out,
  ], { stdio: ["ignore", sink ? "pipe" : "inherit", "inherit"] });
  if (sink) { sink.on("error", () => {}); encoder.stdout.pipe(sink); }
  const [code] = await once(encoder, "exit");
  if (code !== 0) throw Error("The encoder failed");
  return { crop, seconds };
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const [mode, seconds, out] = process.argv.slice(2);
  if (mode === "preview" && Number(seconds) >= 3 && Number(seconds) <= 120 && /^\/.+\.flv$/.test(out || "")) {
    console.log(JSON.stringify(await film(Number(seconds), out)));
  } else if (mode === "live" && Number(seconds) >= 30 && Number(seconds) <= 3600 && !out) {
    const relay = spawn("ssh", ["-T", "-oBatchMode=yes", "-oServerAliveInterval=5", "-oServerAliveCountMax=2", "jasellite",
      "cd ~/rax-live/toolchain/tv/rax-live && .venv/bin/python relay.py live"], { stdio: ["pipe", "ignore", "inherit"] });
    try { console.log(JSON.stringify(await film(Number(seconds), relay.stdin))); }
    finally { relay.stdin.end(); await Promise.race([once(relay, "exit"), new Promise(r => setTimeout(r, 8000))]); relay.kill(); }
  } else {
    console.error("Use: roblox-screen.mjs preview SECONDS /abs/out.flv | live SECONDS");
    process.exit(2);
  }
}
