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
import { unlinkSync } from "node:fs";
// Kilobits a second of picture (RAX_TV_ROBLOX_RATE). 4500 was thin for a bowl full of small coloured tiles.
const RATE = Math.max(2500, Math.min(9000, Number(process.env.RAX_TV_ROBLOX_RATE) || 6500));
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

// 🪟 The recorder films the screen where the window sits, so a window laid over it would go out too.
// The screen's windows, front to back (CoreGraphics, read through osascript); → the name of the first
// one that lies over the filmed column, or null. Nothing is filmed while there is one.
const WINDOWS = `ObjC.import('CoreGraphics');
function run() {
  const list = ObjC.deepUnwrap(ObjC.castRefToObject($.CGWindowListCopyWindowInfo(1 | 16, 0))), out = [];
  for (const w of list) { if (w.kCGWindowLayer !== 0) continue; const b = w.kCGWindowBounds; out.push([w.kCGWindowOwnerName, b.X, b.Y, b.Width, b.Height].join('\\t')); }
  return out.join('\\n');
}`;
export function over(rows, [x, y, w, h], bar = BAR) {
  const tall = h - bar, wide = Math.min(w, tall * VIEW.width / VIEW.height), high = wide * VIEW.height / VIEW.width;
  const left = x + (w - wide) / 2, top = y + bar + (tall - high) / 2;
  for (const [name, wx, wy, ww, wh] of rows) {
    if (name === "Roblox") return null;
    if (wx < left + wide && wx + ww > left && wy < top + high && wy + wh > top) return name;
  }
  return "no Roblox window";
}
function covered() {
  const text = execFileSync("osascript", ["-l", "JavaScript", "-e", WINDOWS], { encoding: "utf8" });
  const rows = text.trim().split("\n").map(line => line.split("\t")).map(([name, ...n]) => [name, ...n.map(Number)]);
  return over(rows, windowBox());
}

function screenIndex() {
  const list = spawn("ffmpeg", ["-hide_banner", "-f", "avfoundation", "-list_devices", "true", "-i", ""], { stdio: ["ignore", "ignore", "pipe"] });
  return new Promise(done => { let text = ""; list.stderr.on("data", d => text += d); list.on("exit", () => done(text.match(/\[(\d+)\] Capture screen 0/)?.[1])); });
}

async function film(seconds, out) {
  const sink = typeof out === "string" ? null : out;
  const first = covered();
  if (first) throw Error("Not filming: the Roblox window is covered by " + first);
  const crop = column(windowBox()), screen = await screenIndex();
  if (!screen) throw Error("No screen to capture");
  const sound = process.env.RAX_TV_SCREEN_SOUND;
  // 🔊 The Roblox app's own sound and nothing else of this Mac (roblox-hear.swift, built to RAX_TV_HEAR):
  // f32le stereo 48 kHz down a named pipe, as the encoder's second input.
  const hearBin = process.env.RAX_TV_HEAR, pipe = `/tmp/rax-hear-${process.pid}.fifo`;
  let hear = null;
  if (hearBin) {
    execFileSync("mkfifo", [pipe]);
    hear = spawn("/bin/sh", ["-c", `exec "${hearBin}" com.roblox.RobloxPlayer > ${pipe}`], { stdio: ["ignore", "ignore", "inherit"] });
  }
  const encoder = spawn("ffmpeg", [
    "-hide_banner", "-loglevel", "error", "-nostdin", "-y",
    "-f", "avfoundation", "-framerate", String(FPS), "-capture_cursor", "0", "-i", `${screen}:${sound || "none"}`,
    ...(hear ? ["-f", "f32le", "-ar", "48000", "-ac", "2", "-i", pipe] : sound ? [] : ["-f", "lavfi", "-i", "anullsrc=r=48000:cl=stereo"]),
    "-t", String(seconds), "-map", "0:v", "-map", sound ? "0:a" : "1:a",
    "-vf", `crop=${crop.w}:${crop.h}:${crop.x}:${crop.y},scale=${VIEW.width}:${VIEW.height}:flags=lanczos:out_color_matrix=bt709:out_range=tv,format=yuv420p,setsar=1,fps=${FPS}`,
    // (The screen's colours said out loud, so no player guesses them: without these the picture goes out untagged and is shown washed or shifted.)
    "-colorspace", "bt709", "-color_primaries", "bt709", "-color_trc", "bt709", "-color_range", "tv",
    "-c:v", "h264_videotoolbox", "-realtime", "1", "-pix_fmt", "yuv420p", "-g", String(FPS * 2),
    "-b:v", RATE + "k", "-maxrate", Math.round(RATE * 1.15) + "k", "-bufsize", RATE * 2 + "k", "-profile:v", "high", "-c:a", "aac", "-b:a", "192k", "-ar", "48000",
    "-f", "flv", "-flvflags", "no_duration_filesize", sink ? "pipe:1" : out,
  ], { stdio: ["ignore", sink ? "pipe" : "inherit", "inherit"] });
  if (sink) { sink.on("error", () => {}); encoder.stdout.pipe(sink); }
  encoder.once("exit", () => { if (hear) hear.kill(); try { unlinkSync(pipe); } catch {} });
  // Looked at once a second: the moment anything lies over the column, the filming ends.
  let stopped = null;
  const watch = setInterval(() => {
    let by; try { by = covered(); } catch { by = "the window list failed"; }
    if (by) { stopped = by; encoder.kill("SIGKILL"); }
  }, 1000);
  const [code] = await once(encoder, "exit");
  clearInterval(watch);
  if (stopped) return { crop, stopped: "covered by " + stopped };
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
    // TikTok holds a saved input at a preview: Go LIVE and End are pressed in LIVE Center by the seat's own tool.
    // The show's name on TikTok, set as Go LIVE is pressed (studio-tiktok.mjs:35 allows letters, digits, spaces and . ! ? _ -, 31 at most).
    const TITLE = process.env.RAX_TV_ROBLOX_TITLE || "play raX on Roblox! #roblox";
    if (!/^[a-zA-Z0-9][a-zA-Z0-9 .!?_#-]{1,30}$/.test(TITLE)) throw Error("That title will not go on TikTok");
    const center = task => spawn("ssh", ["-T", "-oBatchMode=yes", "jasellite",
      `cd ~/.local/share/rax-live-seat/current/toolchain/tv/rax-live && RAX_TV_DASHBOARD='${JSON.stringify({ title: TITLE, topic: process.env.RAX_TV_ROBLOX_TOPIC || "Roblox" })}' node studio-tiktok.mjs ${task}`], { stdio: ["ignore", "inherit", "inherit"] });
    const go = setTimeout(() => center("publish"), 15000);
    // The room is told TikTok's count for its live row, and with RAX_TV_ROBLOX_CHAT=on what the watchers
    // say (roblox-chat.mjs). "none" tells it nothing. It is its own process: the film does not wait on it.
    const told = process.env.RAX_TV_ROBLOX_CHAT === "none" ? null : spawn(process.execPath,
      [fileURLToPath(new URL("./roblox-chat.mjs", import.meta.url)), process.env.RAX_TV_ROBLOX_CHAT === "on" ? "live" : "counts", String(Math.max(30, Number(seconds)))],
      { stdio: ["ignore", "ignore", "inherit"] });
    told?.on("error", () => {});
    try { console.log(JSON.stringify(await film(Number(seconds), relay.stdin))); }
    finally {
      clearTimeout(go);
      told?.kill();
      relay.stdin.end(); await Promise.race([once(relay, "exit"), new Promise(r => setTimeout(r, 8000))]); relay.kill();
      await once(center("stop"), "exit");
    }
  } else {
    console.error("Use: roblox-screen.mjs preview SECONDS /abs/out.flv | live SECONDS");
    process.exit(2);
  }
}
