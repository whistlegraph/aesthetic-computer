// The Roblox raX room through Roblox's own Web Play, in Chrome, for the same
// relay as the Rax camera: one H.264 picture and stereo AAC in FLV.
//
//   node roblox-camera.mjs signin                      a window, to sign the camera's account in
//   node roblox-camera.mjs login                       the same with no window, from the vault's name and password
//   node roblox-camera.mjs check [shot.png]            signed in? which GPU? one JSON line
//   node roblox-camera.mjs preview 10 /abs/out.flv [shot.png]   a private recording
//
// Web Play needs a signed-in account. The profile holds it. Never print a cookie.
import { spawn } from "node:child_process";
import { once } from "node:events";
import { readFileSync } from "node:fs";
import { homedir } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";
import { setTimeout as sleep } from "node:timers/promises";
import { videoRates } from "./live-timing.mjs";
import { gpuFlags } from "./gpu-browser.mjs";

export const FPS = 30, RATE = 48000, VIEW = { width: 720, height: 1280 };
const BYTES = 4; // one stereo sample, 16 bits a side

export const profilePath = () =>
  process.env.RAX_TV_ROBLOX_PROFILE || join(homedir(), ".local/share/rax-roblox-camera");

// The raX place, unless another is named. → "https://play.roblox.com/games/start?placeId=…"
export function playUrl(place = process.env.RAX_TV_ROBLOX_PLACE) {
  place ||= JSON.parse(readFileSync(new URL("../../../roblox/titles/rax/title.json", import.meta.url), "utf8")).target.placeId;
  if (!/^[1-9]\d{5,18}$/.test(String(place))) throw Error("Invalid Roblox place");
  return `https://play.roblox.com/games/start?placeId=${place}`;
}

// Sound arrives from the page in bursts and leaves on the encoder's clock.
// A late page gets silence, and a page that ran ahead loses its oldest sound.
export function soundReserve(limit = RATE * BYTES * 0.4) {
  let held = [], size = 0;
  return {
    get size() { return size; },
    push(sound) {
      held.push(sound); size += sound.length;
      while (size > limit) size -= held.shift().length;
    },
    take(bytes) {
      const out = Buffer.alloc(bytes);
      for (let at = 0; at < bytes && held.length; ) {
        const n = Math.min(held[0].length, bytes - at);
        held[0].copy(out, at, 0, n);
        at += n; size -= n;
        if (n === held[0].length) held.shift(); else held[0] = held[0].subarray(n);
      }
      return out;
    },
  };
}

// How many whole frames or samples are due by now, beyond those already sent.
export const due = (elapsedMs, perSecond, sent) => Math.max(0, Math.floor(elapsedMs * perSecond / 1000) - sent);

// Runs in the page before Roblox does. Whatever a context sends to its
// speakers is also handed to `raxSound`, as 48 kHz stereo, 16 bits.
function tapSound() {
  const Real = window.AudioContext;
  if (!Real || window.raxTapped) return;
  window.raxTapped = true;
  const connect = AudioNode.prototype.connect, taps = new WeakMap();
  const tap = context => {
    if (taps.has(context)) return taps.get(context);
    const node = context.createScriptProcessor(2048, 2, 2);
    node.onaudioprocess = ({ inputBuffer }) => {
      const l = inputBuffer.getChannelData(0), r = inputBuffer.getChannelData(1);
      const pcm = new Int16Array(l.length * 2);
      for (let i = 0; i < l.length; i++) {
        pcm[2 * i] = Math.max(-1, Math.min(1, l[i])) * 32767;
        pcm[2 * i + 1] = Math.max(-1, Math.min(1, r[i])) * 32767;
      }
      const bytes = new Uint8Array(pcm.buffer);
      let text = "";
      for (let i = 0; i < bytes.length; i += 4096) text += String.fromCharCode(...bytes.subarray(i, i + 4096));
      window.raxSound?.(btoa(text));
    };
    connect.call(node, context.destination); // it plays nothing, and runs only while connected
    taps.set(context, node);
    return node;
  };
  AudioNode.prototype.connect = function (to, ...rest) {
    if (to instanceof AudioDestinationNode && to.context instanceof Real) connect.call(this, tap(to.context), rest[0]);
    return connect.call(this, to, ...rest);
  };
  window.AudioContext = class extends Real {
    constructor(options) { super({ ...options, sampleRate: 48000 }); }
  };
}

async function open({ headless = true } = {}) {
  const { chromium } = await import("playwright-core");
  const linux = process.platform === "linux";
  const context = await chromium.launchPersistentContext(profilePath(), {
    headless, channel: process.env.RAX_TV_ROBLOX_CHANNEL || "chrome", viewport: headless ? VIEW : null,
    args: [
      "--autoplay-policy=no-user-gesture-required",
      "--disable-background-timer-throttling", "--disable-renderer-backgrounding",
      ...(headless ? ["--mute-audio", "--enable-gpu"] : []),
      ...(linux && headless ? [...gpuFlags, "--enable-unsafe-webgpu"] : []),
    ],
  });
  return { context, page: context.pages()[0] || (await context.newPage()) };
}

// → { signedIn, name, gpu }. The name is the camera's own public Roblox name.
async function state(page) {
  await page.goto("https://www.roblox.com/home", { waitUntil: "domcontentloaded", timeout: 30000 });
  return page.evaluate(async () => {
    const who = await fetch("https://users.roblox.com/v1/users/authenticated", { credentials: "include" });
    const adapter = await navigator.gpu?.requestAdapter();
    const info = adapter?.info;
    return {
      signedIn: who.ok, name: who.ok ? (await who.json()).name : null,
      gpu: info ? [info.vendor, info.architecture, info.description].filter(Boolean).join(" ") || "unnamed" : null,
    };
  });
}

const encoderFor = platform =>
  platform === "darwin" ? ["-c:v", "h264_videotoolbox", "-realtime", "1"]
    : process.env.RAX_TV_GPU === "1" ? ["-c:v", "h264_nvenc", "-preset", "p4", "-tune", "ll", "-bf", "0"]
    : ["-c:v", "libx264", "-preset", "veryfast", "-tune", "zerolatency"];

// Films the room for `seconds` into `out`. → what it saw, as numbers.
// `out` is a file path, or a writable stream the FLV is piped into.
async function film(page, seconds, out) {
  const sink = typeof out === "string" ? null : out;
  const sound = soundReserve();
  let heard = 0, frame, frames = 0;
  await page.context().exposeFunction("raxSound", text => { const b = Buffer.from(text, "base64"); heard += b.length; sound.push(b); });
  await page.context().addInitScript(tapSound);
  await page.goto(playUrl(), { waitUntil: "domcontentloaded", timeout: 45000 });
  const cdp = await page.context().newCDPSession(page);
  cdp.on("Page.screencastFrame", ({ data, sessionId }) => {
    cdp.send("Page.screencastFrameAck", { sessionId }).catch(() => {});
    frame = Buffer.from(data, "base64"); frames++;
  });
  await cdp.send("Page.startScreencast", { format: "jpeg", quality: 90, everyNthFrame: 1 });
  for (let n = 0; !frame && n < 100; n++) await sleep(100);
  if (!frame) throw Error("Chrome sent no picture");
  const [bitrate, maxrate, bufsize] = videoRates(VIEW.width, FPS, true);
  const encoder = spawn("ffmpeg", [
    "-hide_banner", "-loglevel", "error", "-nostdin", "-y",
    "-f", "mjpeg", "-framerate", String(FPS), "-i", "pipe:0",
    "-f", "s16le", "-ar", String(RATE), "-ac", "2", "-i", "pipe:3",
    "-map", "0:v", "-map", "1:a", "-vf", `scale=${VIEW.width}:${VIEW.height},setsar=1`,
    ...encoderFor(process.platform), "-pix_fmt", "yuv420p", "-g", String(FPS * 2),
    "-b:v", bitrate, "-maxrate", maxrate, "-bufsize", bufsize, "-c:a", "aac", "-b:a", "192k",
    "-f", "flv", "-flvflags", "no_duration_filesize", sink ? "pipe:1" : out,
  ], { stdio: ["pipe", sink ? "pipe" : "inherit", "inherit", "pipe"] });
  if (sink) { sink.on("error", () => {}); encoder.stdout.pipe(sink); }
  encoder.stdin.on("error", () => {}); encoder.stdio[3].on("error", () => {});
  const start = performance.now();
  let pictures = 0, samples = 0;
  while (performance.now() - start < seconds * 1000 && encoder.exitCode === null) {
    const elapsed = performance.now() - start;
    for (let n = due(elapsed, FPS, pictures); n > 0; n--, pictures++) encoder.stdin.write(frame);
    const more = due(elapsed, RATE, samples);
    if (more) { encoder.stdio[3].write(sound.take(more * BYTES)); samples += more; }
    await sleep(8);
  }
  encoder.stdin.end(); encoder.stdio[3].end();
  const [code] = encoder.exitCode === null ? await once(encoder, "exit") : [encoder.exitCode];
  if (code !== 0) throw Error("The encoder failed");
  return { pictures, fresh: frames, fps: +(frames / seconds).toFixed(1), soundSeconds: +(heard / BYTES / RATE).toFixed(1), url: page.url().split("?")[0] };
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const [mode, ...rest] = process.argv.slice(2);
  if (mode === "signin") {
    const { context, page } = await open({ headless: false });
    await page.goto(rest[0] === "new" ? "https://www.roblox.com/" : "https://www.roblox.com/login"); // signed out, the front page is the sign-up form
    console.log("Sign the camera's account in, then close the window.");
    await once(context, "close");
  } else if (mode === "check" && rest.length <= 1) {
    const { context, page } = await open();
    try {
      const found = await state(page);
      if (rest[0]) await page.screenshot({ path: rest[0] });
      console.log(JSON.stringify(found));
      process.exitCode = found.signedIn && found.gpu ? 0 : 1;
    } finally { await context.close(); }
  } else if (mode === "login" && !rest.length) {
    // Roblox ends a session that moves to another address, so each host signs
    // in for itself, with the vault's roblox/camera.env in its environment.
    const { ROBLOX_CAMERA_USERNAME: name, ROBLOX_CAMERA_PASSWORD: word } = process.env;
    if (!name || !word) throw Error("Set ROBLOX_CAMERA_USERNAME and ROBLOX_CAMERA_PASSWORD from the vault");
    const { context, page } = await open({ headless: process.env.RAX_TV_ROBLOX_WINDOW !== "1" });
    try {
      let found = await state(page);
      if (!found.signedIn) {
        await page.goto("https://www.roblox.com/login", { waitUntil: "domcontentloaded", timeout: 30000 });
        await page.locator("#login-username").fill(name);
        await page.locator("#login-password").fill(word);
        await page.locator("#login-password").press("Enter");
        // A check by a person, if Roblox asks for one, has two minutes in a window.
        await page.waitForURL(url => !url.pathname.startsWith("/login"), { timeout: 120000 }).catch(() => {});
        found = await state(page);
      }
      console.log(JSON.stringify(found));
      process.exitCode = found.signedIn ? 0 : 1;
    } finally { await context.close(); }
  } else if (mode === "preview"&& Number(rest[0]) >= 3 && Number(rest[0]) <= 120 && /^\/.+\.flv$/.test(rest[1] || "")) {
    const { context, page } = await open();
    try {
      const found = await state(page);
      if (!found.signedIn) throw Error("The camera is signed out. Run rax-tv roblox-signin.");
      const saw = await film(page, Number(rest[0]), rest[1]);
      if (rest[2]) await page.screenshot({ path: rest[2] });
      console.log(JSON.stringify({ ...found, ...saw }));
    } finally { await context.close(); }
  } else if (mode === "live" && Number(rest[0]) >= 30 && Number(rest[0]) <= 3600 && rest.length <= 2) {
    // On air: the same picture, piped to the relay on jasellite, which sends
    // it to the saved TikTok input (relay.py live). It ends after SECONDS.
    const { context, page } = await open();
    const relay = spawn("ssh", ["-T", "-oBatchMode=yes", "-oServerAliveInterval=5", "-oServerAliveCountMax=2", "jasellite",
      "cd ~/rax-live/toolchain/tv/rax-live && .venv/bin/python relay.py live"], { stdio: ["pipe", "ignore", "inherit"] });
    try {
      const found = await state(page);
      if (!found.signedIn) throw Error("The camera is signed out. Run rax-tv roblox-signin.");
      const shot = rest[1] && setTimeout(() => page.screenshot({ path: rest[1] }).catch(() => {}), 25000);
      const saw = await film(page, Number(rest[0]), relay.stdin);
      clearTimeout(shot);
      console.log(JSON.stringify({ ...found, ...saw }));
    } finally { relay.stdin.end(); relay.kill(); await context.close(); }
  } else {
    console.error("Use: roblox-camera.mjs signin | login | check [shot.png] | preview SECONDS /abs/out.flv [shot.png] | live SECONDS [shot.png]");
    process.exit(2);
  }
}
