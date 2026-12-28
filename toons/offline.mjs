// node toons/offline.mjs episode [folder]
// One HTML file that plays a toon with no server: the player, the drawing and
// the printed sound inside it. Tap to play, tap again to join in. Space pauses
// and R starts over.
import { createRequire } from "node:module";
import { spawnSync } from "node:child_process";
import { existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";
import { stage } from "../system/public/aesthetic.computer/lib/toon.mjs";
import { rate, soundtrack } from "./sound.mjs";
import { dub } from "./voices.mjs";

const lib = fileURLToPath(new URL("../system/public/aesthetic.computer/lib/toon.mjs", import.meta.url));

// The page's own script. The sound is the clock, so picture and voices cannot drift apart.
const player = `
import { stage } from ${JSON.stringify(lib)};
const toon = JSON.parse(document.getElementById("toon").textContent), show = stage(toon);
const canvas = document.querySelector("canvas"), g = canvas.getContext("2d");
const tape = document.getElementById("tape"), button = document.querySelector("button");
const poster = toon.manifest?.poster ?? 0;
let taps = [], on = false, last = -1;
function fit() {
  const d = Math.min(globalThis.devicePixelRatio || 1, 2);
  canvas.width = Math.round(innerWidth * d);
  canvas.height = Math.round(innerHeight * d);
  last = -1;
}
const frame = () => Math.min(show.frames - 1, Math.floor(tape.currentTime * show.fps));
function tick() {
  const f = on ? frame() : poster;
  if (f !== last) {
    if (on) show.draw(g, f, { taps });
    else show.draw(g, f);
    last = f;
  }
  requestAnimationFrame(tick);
}
function start() {
  taps = [];
  tape.currentTime = 0;
  tape.play();
  on = true;
  last = -1;
}
tape.addEventListener("ended", () => { on = false; last = -1; });
button.addEventListener("pointerdown", e => {
  if (!on) return start();
  if (tape.paused) return tape.play();
  if (!toon.tap) return;
  taps.push({ x: e.clientX / innerWidth, y: e.clientY / innerHeight, frame: frame() });
  if (taps.length > 24) taps.shift();
  last = -1;
});
addEventListener("keydown", e => {
  if (e.code === "Space") {
    e.preventDefault();
    if (!on) start();
    else if (tape.paused) tape.play();
    else tape.pause();
  }
  if (e.key === "r" || e.key === "R") start();
});
addEventListener("resize", fit);
fit();
tick();
`;

export async function load(name) {
  if (name.endsWith(".json")) return JSON.parse(readFileSync(name, "utf8"));
  const file = existsSync(name) ? resolve(name) : resolve("toons/episodes", name + ".mjs");
  return (await import(pathToFileURL(file))).default;
}

/** The whole cartoon as one page of HTML. */
export async function page(toon) {
  const system = createRequire(new URL("../system/package.json", import.meta.url));
  const { build } = system("esbuild");
  const { outputFiles } = await build({
    stdin: { contents: player, resolveDir: process.cwd(), loader: "js" },
    bundle: true, write: false, minify: true, target: "es2022", format: "iife",
  });
  // Print the sound once, voices and all, and carry it inside the page.
  const show = stage(toon), temp = mkdtempSync(join(tmpdir(), "toon-"));
  let tape;
  try {
    const [left, right] = dub(soundtrack(show.cues, show.frames, show.fps), toon, rate);
    const pcm = Buffer.alloc(left.length * 8);
    for (let i = 0; i < left.length; i++) {
      pcm.writeFloatLE(left[i], i * 8);
      pcm.writeFloatLE(right[i], i * 8 + 4);
    }
    writeFileSync(join(temp, "tape.f32"), pcm);
    const made = spawnSync("ffmpeg", ["-nostdin", "-v", "error", "-y", "-f", "f32le", "-ar", String(rate), "-ac", "2", "-i", join(temp, "tape.f32"),
      "-c:a", "aac", "-b:a", "128k", "-movflags", "+faststart", join(temp, "tape.m4a")], { stdio: ["ignore", "ignore", "inherit"] });
    if (made.status !== 0) throw Error("ffmpeg could not print the sound");
    tape = readFileSync(join(temp, "tape.m4a")).toString("base64");
  } finally {
    rmSync(temp, { recursive: true, force: true });
  }
  const { title = "AC Toons", description = "" } = toon.manifest || {};
  const plain = text => text.replace(/[&<>"]/g, c => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" })[c]);
  const drawing = JSON.stringify({ ...toon, takes: undefined }).replace(/</g, "\\u003c");
  return `<!doctype html>
<html lang="en"><head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1, viewport-fit=cover">
<meta name="theme-color" content="${toon.stage?.ink || "#191835"}">
<title>${plain(title)}</title>
<style>
* { margin:0; padding:0; border:0 }
body { background:${toon.stage?.ink || "#191835"}; overflow:hidden }
button,canvas { display:block; width:100%; height:100% }
button { position:fixed; inset:0; cursor:pointer; background:none; touch-action:manipulation; -webkit-tap-highlight-color:transparent }
button:focus-visible { outline:4px solid #ffdc31; outline-offset:-5px }
</style></head>
<body><button aria-label="Play ${plain(title)}"><canvas>${plain(description)}</canvas></button>
<audio id="tape" preload="auto" src="data:audio/mp4;base64,${tape}"></audio>
<script type="application/json" id="toon">${drawing}</script>
<script>${outputFiles[0].text.replace(/<\/script/g, "<\\/script")}</script></body></html>`;
}

if (import.meta.url === pathToFileURL(process.argv[1] || "").href) {
  const [episode, folder = "toons/out"] = process.argv.slice(2);
  if (!episode) throw Error("node toons/offline.mjs episode [folder]");
  const toon = await load(episode), html = await page(toon), file = join(folder, (toon.manifest?.code || "toon") + ".html");
  mkdirSync(folder, { recursive: true });
  writeFileSync(file, html);
  console.log(file, Buffer.byteLength(html), "bytes");
}
