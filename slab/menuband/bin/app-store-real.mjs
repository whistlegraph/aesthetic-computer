#!/usr/bin/env node
// app-store-real.mjs — Mac App Store screenshots from the REAL Menu Band UI.
//
// Renders true-UI PNGs through the app's own headless capture modes
// (`--render-menubar`, `--render-popover`, `--render-keymap`,
// `--render-polyrhythm`), then sets each on one shared slide system: a plum
// backdrop, one headline per slide, and the real surface enlarged until it
// dominates the frame. One claim per slide.
//
//   node bin/app-store-real.mjs            build the sandboxed binary + render
//   node bin/app-store-real.mjs --no-build reuse .build/debug/MenuBand
//
// Output: 2880×1800 PNGs in ~/Desktop/MenuBand-AppStore-Real/ (review) and
//         fastlane/screenshots/en-US/ (what `fastlane mac shots` uploads).

import { execFileSync } from "node:child_process";
import { mkdirSync, readFileSync, writeFileSync, existsSync, rmSync, readdirSync } from "node:fs";
import { resolve, dirname } from "node:path";
import { fileURLToPath } from "node:url";
import { homedir } from "node:os";

const __dirname = dirname(fileURLToPath(import.meta.url));
const ROOT = resolve(__dirname, "..");
const BIN = resolve(ROOT, ".build/debug/MenuBand");
const DESK = resolve(homedir(), "Desktop/MenuBand-AppStore-Real");
const RAW = resolve(DESK, "raw");
const FL = resolve(ROOT, "fastlane/screenshots/en-US");
const ASSETS = resolve(__dirname, "menubar-assets");
const CHROME = "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome";
const W = 1440, H = 900, DPR = 2;   // laid out at 1440×900, shot at 2880×1800

mkdirSync(RAW, { recursive: true });
mkdirSync(FL, { recursive: true });

// Always capture the sandboxed product: a direct-build binary carries host
// integrations (Spotify, Juke, Air) that never ship in the Mac App Store.
if (!process.argv.includes("--no-build")) {
  console.log("building sandboxed App Store capture binary…");
  execFileSync("swift", ["build", "-Xswiftc", "-DMAC_APP_STORE"], { cwd: ROOT, stdio: "inherit" });
}
if (!existsSync(BIN)) { console.error(`missing capture binary: ${BIN}`); process.exit(1); }

// ── 1. real UI surfaces ─────────────────────────────────────────────────────
const render = (out, args) =>
  execFileSync(BIN, [...args, "--out", resolve(RAW, out), "--scale", "3"], { stdio: "ignore" });
console.log("rendering real UI surfaces…");
render("menubar.png", ["--render-menubar", "--light"]);
render("ocarina.png", ["--render-menubar", "--light", "--ocarina"]);
render("popover.png", ["--render-popover", "--lang", "en", "--program", "0"]);
render("keymap.png", ["--render-keymap", "--lang", "en", "--program", "0", "--keymap", "milkyTracker"]);
// Off-beat phase so the three hands sit at distinct angles.
render("poly.png", ["--render-polyrhythm", "--pattern", "3:4:5", "--phase", "0.41", "--bpm", "75", "--light"]);

const dims = (f) => { const b = readFileSync(resolve(RAW, f)); return { w: b.readUInt32BE(16), h: b.readUInt32BE(20) }; };
const crop = (src, out, geom) =>
  execFileSync("magick", [resolve(RAW, src), "-crop", geom, "+repage", resolve(RAW, out)], { stdio: "ignore" });

// Crops chosen so the claimed state fills the frame (Slidecop).
{
  const p = dims("popover.png");
  // The instrument board: LCD, voice name, MIDI/sample row, 128-cell grid.
  crop("popover.png", "pop-board.png", `${p.w}x${Math.round(p.h * 0.795)}+0+0`);
  // MIDI OUT: LCD + voice + the MIDI/sample row and the first grid rows.
  crop("popover.png", "pop-midi.png", `${p.w}x${Math.round(p.h * 0.238)}+0+0`);
  const k = dims("keymap.png");
  // Keymap without the empty margin above the LCD.
  crop("keymap.png", "keymap-crop.png", `${k.w}x${Math.round(k.h * 0.49)}+0+${Math.round(k.h * 0.415)}`);
  const y = dims("poly.png");
  // The three rhythm circles and the tempo; the pad below is a separate idea.
  crop("poly.png", "poly-crop.png", `${y.w}x${Math.round(y.h * 0.6)}+0+0`);
}

const uri = (f, dir = RAW) => `data:image/png;base64,${readFileSync(resolve(dir, f)).toString("base64")}`;

// ── 2. slides ───────────────────────────────────────────────────────────────
// Rainbow under the piano keys, in key order; each slide takes one as accent.
const KEY = ["#e8463a", "#f39a2b", "#f2cf2e", "#3fb950", "#3b82f6", "#8b5cf6"];

// A real surface on a white plate (the captures have vibrancy backgrounds).
const plate = (f, { width, height, radius = 22, pad = 0 }) => {
  const d = dims(f);
  const w = width ?? Math.round(height * d.w / d.h);
  const h = height ?? Math.round(width * d.h / d.w);
  return `<div class="plate" style="width:${w + pad * 2}px;height:${h + pad * 2}px;padding:${pad}px;border-radius:${radius}px">
    <img src="${uri(f)}" style="width:${w}px;height:${h}px"></div>`;
};

// A menu-bar strip set into a light menu bar slice: Apple logo left,
// system glyphs right, so the strip reads as living in the menu bar.
const bar = (f, height) => {
  const d = dims(f);
  const w = Math.round(height * d.w / d.h);
  const ic = Math.round(height * 0.42);
  return `<div class="bar" style="height:${Math.round(height * 1.5)}px;border-radius:${Math.round(height * 0.32)}px;gap:${Math.round(height * 0.36)}px;padding:0 ${Math.round(height * 0.5)}px">
    <img src="${uri("sf-apple.png", ASSETS)}" style="height:${ic}px">
    <span class="spacer"></span>
    <img src="${uri(f)}" style="width:${w}px;height:${height}px">
    <img src="${uri("sf-control.png", ASSETS)}" style="height:${ic}px">
    <img src="${uri("sf-wifi.png", ASSETS)}" style="height:${ic}px">
  </div>`;
};

const SLIDES = [
  { file: "00-menu-bar", accent: KEY[0], layout: "top",
    title: "A piano in your menu bar.",
    sub: "Click a key and it plays. No window, no setup.",
    body: () => bar("menubar.png", 66) },
  { file: "01-instruments", accent: KEY[1], layout: "side",
    title: "128 instruments, one click each.",
    sub: "Piano to pan flute, from the built-in General MIDI set.",
    body: () => plate("pop-board.png", { height: 780 }) },
  { file: "02-keyboard", accent: KEY[2], layout: "top",
    title: "Play it from your keyboard.",
    sub: "Two octaves under your fingers, layouts for trackers and DAWs.",
    body: () => plate("keymap-crop.png", { width: 1060, pad: 10 }) },
  { file: "03-ocarina", accent: KEY[3], layout: "top",
    title: "Now an ocarina, too.",
    sub: "Switch from Piano to Ocarina. Five buttons: L R A Y X.",
    body: () => bar("ocarina.png", 88) },
  { file: "04-midi", accent: KEY[4], layout: "side",
    title: "Send every note to your DAW.",
    sub: "Virtual MIDI out for Logic, Ableton, plugins and hardware.",
    body: () => plate("pop-midi.png", { width: 760 }) },
  { file: "05-polyrhythm", accent: KEY[5], layout: "top",
    title: "Hear three rhythms at once.",
    sub: "A polyrhythm trainer, one circle per rhythm.",
    body: () => plate("poly-crop.png", { width: 1080, pad: 20, radius: 30 }) },
];

const html = (s, i) => `<!doctype html><meta charset="utf8"><style>
  *{margin:0;padding:0;box-sizing:border-box}
  html,body{width:${W}px;height:${H}px;overflow:hidden}
  body{font-family:-apple-system,"SF Pro Display",sans-serif;color:#fff;
    background:radial-gradient(120% 90% at 50% ${s.layout === "top" ? "78%" : "50%"}, #3a2766 0%, #1d1336 55%, #120b22 100%);
    display:flex;position:relative}
  body.top{flex-direction:column;align-items:center;padding-top:96px}
  body.side{flex-direction:row;align-items:center;padding:0 88px;gap:72px}
  .copy{max-width:${s.layout === "top" ? 1200 : 520}px;${s.layout === "top" ? "text-align:center" : ""}}
  .dots{display:flex;gap:10px;margin-bottom:30px;${s.layout === "top" ? "justify-content:center" : ""}}
  .dots i{display:block;width:44px;height:8px;border-radius:4px;background:rgba(255,255,255,.16)}
  .dots i.on{background:${s.accent}}
  h1{font-size:${s.layout === "top" ? 84 : 76}px;line-height:1.0;letter-spacing:-2.5px;font-weight:800}
  p{margin-top:24px;font-size:30px;line-height:1.3;color:rgba(255,255,255,.74);font-weight:500}
  .stage{flex:1;display:flex;align-items:center;justify-content:center;
    ${s.layout === "top" ? "width:100%;padding-bottom:40px" : ""}}
  .plate{background:#fff;overflow:hidden;
    box-shadow:0 50px 90px -30px rgba(0,0,0,.7),0 0 0 1px rgba(255,255,255,.08),0 0 140px -20px ${s.accent}55}
  .plate img{display:block}
  .bar{display:flex;align-items:center;background:rgba(246,244,250,.96);
    box-shadow:0 40px 80px -30px rgba(0,0,0,.7),0 0 160px -10px ${s.accent}66}
  .bar img{display:block}
  .bar .spacer{width:40px}
</style>
<body class="${s.layout}">
  <div class="copy">
    <div class="dots">${SLIDES.map((_, j) => `<i class="${j === i ? "on" : ""}"></i>`).join("")}</div>
    <h1>${s.title}</h1>
    <p>${s.sub}</p>
  </div>
  <div class="stage">${s.body()}</div>
</body>`;

console.log("compositing slides…");
for (const f of readdirSync(FL)) rmSync(resolve(FL, f));   // only the current set uploads
SLIDES.forEach((s, i) => {
  const htmlPath = resolve(RAW, `.${s.file}.html`);
  writeFileSync(htmlPath, html(s, i));
  const out = resolve(DESK, `${s.file}.png`);
  execFileSync(CHROME, ["--headless", "--disable-gpu", "--hide-scrollbars",
    `--force-device-scale-factor=${DPR}`, `--window-size=${W},${H}`,
    `--screenshot=${out}`, `file://${htmlPath}`], { stdio: "ignore" });
  // App Store rejects alpha; flatten to an exact 2880×1800.
  execFileSync("magick", [out, "-background", "#120b22", "-alpha", "remove", "-alpha", "off",
    "-resize", `${W * DPR}x${H * DPR}!`, resolve(FL, `${s.file}-${W * DPR}x${H * DPR}.png`)], { stdio: "ignore" });
  console.log(`  ${s.file}.png`);
});
console.log(`\n✓ review: ${DESK}\n✓ staged: ${FL}`);
