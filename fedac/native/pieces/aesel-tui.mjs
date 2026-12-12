// aesel-tui.mjs — Aesel's terminal interface, full screen, on AC OS.
//
// This is the same program that runs in Terminal, PowerShell and a Fedora
// console (aesel/src/terminal-cli.mjs), in a PTY, drawn cell for cell. The
// `aesel` piece beside it is a separate, thinner Aesel written for QuickJS;
// this one is the release itself, so what ships to the other platforms is
// what runs here.
//
// It differs from `terminal` where a general shell and this program want
// different things:
//   - The 8x16 Unicode font, so box lines and symbols are the real glyphs,
//     at an integer scale that keeps about 120 columns on a television.
//   - Block elements (U+2580-259F) are filled rectangles. Aesel draws its
//     pictures and QR codes from them, and they must meet with no seams.
//   - A black ground whatever the system theme is, and the outer cells run
//     on to the screen's edges, so no band shows around the interface.
//   - Escape goes to Aesel (it stops a turn). Ctrl+Escape goes to the prompt.

export const system = "world"; // keeps Escape from the system's jump to prompt

// The launcher sets HOME, PATH, the runtime and the sign-in, then runs `aesel`.
// The image's launcher; a build from before it shipped one runs the drive's.
const LAUNCH = "aesel-tui"; // the name this piece's session goes by
const LAUNCHES = ["/scripts/aesel-tui.sh", "/mnt/aesel/tui.sh"];

// The ground is the terminal's own black: Aesel paints its purple itself,
// cell by cell, once a session is open. (src/pty.c drops OSC 11, by which
// Aesel would name the window's ground; black is what a default cell is.)
// TEXT and CURSOR are aesel/src/render.mjs `palette` text and prompt.
const GROUND = [0, 0, 0];
const TEXT = [255, 255, 255];
const CURSOR = [200, 30, 100];

const ANSI = [
  [0, 0, 0], [205, 49, 49], [13, 188, 121], [229, 229, 16],
  [36, 114, 200], [188, 63, 188], [17, 168, 205], [229, 229, 229],
  [102, 102, 102], [241, 76, 76], [35, 209, 139], [245, 245, 67],
  [59, 142, 234], [214, 112, 214], [41, 184, 219], [255, 255, 255],
];

const CELL = 10; // numbers per cell: ch, fg, bg, bold, fg rgb, bg rgb
const GW = 8, GH = 16; // one glyph of the Unicode font

let grid = null;
let cols = 0, rows = 0;
let scale = 1, cw = GW, ch = GH, ox = 0, oy = 0;
let started = false;
let shift = false, ctrl = false, alt = false;
let blink = 0;
let fps = 0, frames = 0, fpsAt = 0, paintMax = 0, profile = "";
let cpuTotal = 0, cpuIdle = 0, heatZone, battery;
let exitCode = -1;
let looked = null;
let typed = null;

function layout(w, h) {
  scale = Math.max(1, Math.floor(w / 960));
  cw = GW * scale;
  ch = GH * scale;
  const c = Math.min(256, Math.floor(w / cw));
  const r = Math.min(128, Math.floor(h / ch));
  ox = (w - c * cw) >> 1;
  oy = (h - r * ch) >> 1;
  return [c, r];
}

// What the font holds (src/font-unicode.h), and which of it is one cell wide.
function inFont(cp) {
  return (cp >= 0x20 && cp <= 0x7e) || (cp >= 0xa0 && cp <= 0x17f) || (cp >= 0x250 && cp <= 0x2af) ||
    (cp >= 0x391 && cp <= 0x3ce) || (cp >= 0x400 && cp <= 0x4ff) || (cp >= 0x2010 && cp <= 0x2027) ||
    (cp >= 0x2030 && cp <= 0x2044) || (cp >= 0x2190 && cp <= 0x22ff) || (cp >= 0x2500 && cp <= 0x27bf);
}
const narrow = (cp) => cp < 0x2190 || (cp >= 0x2500 && cp <= 0x25ee);

// Quadrant masks for U+2596-259F: 1 upper left, 2 upper right, 4 lower left, 8 lower right.
const QUADRANTS = [4, 8, 1, 13, 9, 7, 11, 2, 6, 14];

// Draw a block element in the current ink. False when `cp` is not one.
function block(box, cp, x, y) {
  if (cp < 0x2580 || cp > 0x259f) return false;
  const hw = cw >> 1, hh = ch >> 1;
  if (cp === 0x2580) box(x, y, cw, hh);
  else if (cp <= 0x2588) { const n = Math.round((ch * (cp - 0x2580)) / 8); box(x, y + ch - n, cw, n); }
  else if (cp <= 0x258f) box(x, y, Math.round((cw * (0x2590 - cp)) / 8), ch);
  else if (cp === 0x2590) box(x + hw, y, cw - hw, ch);
  else if (cp <= 0x2593) return false; // shades: the font's own dither
  else if (cp === 0x2594) box(x, y, cw, Math.max(1, ch >> 3));
  else if (cp === 0x2595) { const n = Math.max(1, cw >> 3); box(x + cw - n, y, n, ch); }
  else {
    const q = QUADRANTS[cp - 0x2596];
    if (q & 1) box(x, y, hw, hh);
    if (q & 2) box(x + hw, y, cw - hw, hh);
    if (q & 4) box(x, y + hh, hw, ch - hh);
    if (q & 8) box(x + hw, y + hh, cw - hw, ch - hh);
  }
  return true;
}

// Emoji are AC's own: the 16x16 colour atlas that laer-klokken draws from
// (disks/common/emoji-atlas, Noto Color Emoji), which is two cells of this
// font exactly. Each glyph is sixteen RGBA colours and 256 four-bit pixels.
const EMOJI_DIRS = ["/lib/emoji-atlas", "/mnt/aesel/emoji"];
const EMOJI_BYTES = 16 * 4 + 128;
let emojiIndex = null, emojiAtlas = null;
const emojiRuns = new Map(); // atlas index -> [x, y, length, r, g, b, a, ...]

function loadEmoji(system) {
  for (const dir of EMOJI_DIRS) {
    const keys = system.readFile?.(dir + "/keys.txt");
    const bytes = system.readFileBytes?.(dir + "/atlas.bin");
    if (!keys || !bytes || !bytes.byteLength) continue;
    emojiAtlas = new Uint8Array(bytes);
    emojiIndex = new Map();
    keys.trim().split(" ").forEach((key, index) => {
      emojiIndex.set(key, index);
      const bare = key.replaceAll("\ufe0f", "");
      if (!emojiIndex.has(bare)) emojiIndex.set(bare, index);
    });
    return;
  }
}

function drawEmoji(ink, box, index, x, y) {
  let runs = emojiRuns.get(index);
  if (!runs) {
    runs = [];
    const palette = index * EMOJI_BYTES, pixels = palette + 64;
    for (let py = 0; py < 16; py++) {
      let from = 0, last = -1;
      for (let px = 0; px <= 16; px++) {
        const pair = px < 16 ? emojiAtlas[pixels + ((py * 16 + px) >> 1)] : 0;
        const c = px < 16 ? (px & 1 ? pair & 15 : pair >> 4) : -1;
        if (c === last) continue;
        const at = palette + last * 4;
        if (last >= 0 && emojiAtlas[at + 3] > 24) runs.push(from, py, px - from, emojiAtlas[at], emojiAtlas[at + 1], emojiAtlas[at + 2], emojiAtlas[at + 3]);
        from = px;
        last = c;
      }
    }
    emojiRuns.set(index, runs);
  }
  for (let i = 0; i < runs.length; i += 7) {
    ink(runs[i + 3], runs[i + 4], runs[i + 5], runs[i + 6]);
    box(x + runs[i] * scale, y + runs[i + 1] * scale, runs[i + 2] * scale, scale);
  }
}

// src/pty.c places by the width table Aesel counts with: a wide glyph holds
// two cells, the second with no character (0), and joiners and variation
// selectors are dropped. So an emoji is its one code point here, drawn from
// the atlas across both cells; two regional indicators in a row are a flag.
const flagLetter = (cp) => cp >= 0x1f1e6 && cp <= 0x1f1ff;

const pack = (r, g, b) => (r << 16) | (g << 8) | b;
const GROUND_KEY = pack(...GROUND);

function foreground(g, i) {
  const fg = g[i + 1];
  if (fg === 255) return pack(g[i + 4], g[i + 5], g[i + 6]);
  if (fg < 16) { const c = ANSI[g[i + 3] && fg < 8 ? fg + 8 : fg]; return pack(c[0], c[1], c[2]); }
  return pack(...TEXT);
}

function background(g, i) {
  const bg = g[i + 2];
  if (bg === 255) return pack(g[i + 7], g[i + 8], g[i + 9]);
  if (bg < 16) { const c = ANSI[bg]; return pack(c[0], c[1], c[2]); }
  return GROUND_KEY;
}

function spawn(system) {
  system.pty.spawn(LAUNCHES.find((path) => system.readFile?.(path)) || LAUNCHES[0], [], cols, rows);
  globalThis.__terminalLastCmd = LAUNCH;
  started = true;
  grid = null;
}

function boot({ system, screen }) {
  [cols, rows] = layout(screen.width, screen.height);
  if (!emojiAtlas) loadEmoji(system);
  // Coming back from the prompt: the session kept running, so attach to it.
  if (system.pty.active && globalThis.__terminalLastCmd === LAUNCH) {
    system.pty.resize(cols, rows);
    grid = null;
    started = true;
    return;
  }
  spawn(system);
}

function paint({ wipe, ink, box, write, system, screen }) {
  const began = Date.now();
  const w = screen.width, h = screen.height;
  wipe(GROUND[0], GROUND[1], GROUND[2]);
  blink++;

  const pty = system.pty;
  const say = (text, line) => write(text, { x: ox + cw * 2, y: oy + ch * (2 + line), font: "unifont", size: scale });
  if (!pty.active) {
    if (pty.exitCode !== undefined) exitCode = pty.exitCode;
    ink(TEXT[0], TEXT[1], TEXT[2]);
    say(exitCode === 0 ? "Aesel ended." : exitCode === 127 ? "Aesel is not installed on this machine." : `Aesel stopped (exit ${exitCode}).`, 0);
    ink(190, 172, 225);
    say("enter: start again   esc: prompt", 2);
    return;
  }

  const [c, r] = layout(w, h);
  if (c !== cols || r !== rows) {
    cols = c;
    rows = r;
    pty.resize(cols, rows);
  }

  if (pty.grid) grid = pty.grid;
  if (!grid) return;
  const g = grid;
  const pc = pty.cols || cols, pr = pty.rows || rows;
  const opts = { x: 0, y: 0, font: "unifont", size: scale };

  for (let y = 0; y < pr; y++) {
    const py = oy + y * ch;
    const row = y * pc * CELL;

    // Grounds, one box for each run of a colour. The screen is rarely a
    // whole number of cells, so the outer cells run on to its edges: no band
    // of another colour is left around the interface.
    const top = y === 0 ? 0 : py, bottom = y === pr - 1 ? h : py + ch;
    let from = 0, key = background(g, row);
    for (let x = 1; x <= pc; x++) {
      const k = x < pc ? background(g, row + x * CELL) : -1;
      if (k === key) continue;
      if (key !== GROUND_KEY) {
        const left = from === 0 ? 0 : ox + from * cw, right = x === pc ? w : ox + x * cw;
        ink((key >> 16) & 255, (key >> 8) & 255, key & 255);
        box(left, top, right - left, bottom - top);
      }
      from = x;
      key = k;
    }

    // Glyphs, one write for each run of an ink.
    let text = "", at = 0, inkKey = -1, bold = 0;
    const flush = () => {
      const run = text.trimEnd();
      text = "";
      if (!run) return;
      ink((inkKey >> 16) & 255, (inkKey >> 8) & 255, inkKey & 255);
      opts.x = ox + at * cw;
      opts.y = py;
      write(run, opts);
      if (bold & 1) { opts.x += 1; write(run, opts); }
      // Underline and strike, a line a pixel of the font thick under the run.
      if (bold & 2) box(ox + at * cw, py + ch - 2 * scale, run.length * cw, scale);
      if (bold & 4) box(ox + at * cw, py + (ch >> 1), run.length * cw, scale);
    };
    for (let x = 0; x < pc; x++) {
      const i = row + x * CELL;
      const cp = g[i];
      if (cp <= 32) { if (text) text += " "; continue; }
      const fk = foreground(g, i);
      if (cp >= 0x2580 && cp <= 0x259f && !(cp >= 0x2591 && cp <= 0x2593)) {
        flush();
        ink((fk >> 16) & 255, (fk >> 8) & 255, fk & 255);
        block(box, cp, ox + x * cw, py);
        continue;
      }
      if (x + 1 < pc && g[i + CELL] === 0) { // a wide glyph, on this cell and the next
        flush();
        let key = String.fromCodePoint(cp), span = 2;
        if (flagLetter(cp) && x + 3 < pc && flagLetter(g[i + 2 * CELL]) && emojiIndex?.has(key + String.fromCodePoint(g[i + 2 * CELL]))) {
          key += String.fromCodePoint(g[i + 2 * CELL]);
          span = 4; // the flag stands on the first letter's cells; the second's stay clear
        }
        const index = emojiIndex?.get(key);
        if (index !== undefined) drawEmoji(ink, box, index, ox + x * cw, py);
        else {
          ink((fk >> 16) & 255, (fk >> 8) & 255, fk & 255);
          opts.x = ox + x * cw;
          opts.y = py;
          write(inFont(cp) ? key : "?", opts);
        }
        x += span - 1;
        continue;
      }
      const known = inFont(cp);
      if (text && (fk !== inkKey || g[i + 3] !== bold || !known || !narrow(cp))) flush();
      if (!text) { at = x; inkKey = fk; bold = g[i + 3]; }
      text += known ? String.fromCodePoint(cp) : "?";
      if (!known || !narrow(cp)) flush(); // drawn alone: its width is not a cell
    }
    flush();
  }

  // A look from another machine: write a new word into /tmp/aesel-tui-look
  // and the cells on screen are written to /tmp/aesel-tui-grid.json, which a
  // script can draw. There is no screenshot on this OS yet.
  // And a hand: the first line of /tmp/aesel-tui-type is a word that marks
  // the request as new, the rest is typed into the session as it is.
  if (blink % 15 === 0) {
    const order = system.readFile?.("/tmp/aesel-tui-type");
    const cut = order ? order.indexOf("\n") : -1;
    if (cut > 0 && order.slice(0, cut) !== typed) {
      typed = order.slice(0, cut);
      pty.write(order.slice(cut + 1));
    }
  }
  if (blink % 30 === 0) {
    const asked = system.readFile?.("/tmp/aesel-tui-look");
    if (asked && asked !== looked) {
      looked = asked;
      system.writeFile("/tmp/aesel-tui-grid.json", JSON.stringify({
        asked, w, h, cols: pc, rows: pr, cw, ch, ox, oy, cursor: [pty.cursorX || 0, pty.cursorY || 0], cells: Array.from(g),
      }));
    }
  }

  // The profiler: one small line in the top left, in the band above the first
  // row where there is one. Frames a second and the slowest paint of the last
  // second, then what the machine says of itself, read once a second: the
  // processor's share and heat, and the draw in watts on battery (a battery
  // that is not discharging reports none, so on the mains it says so).
  const now = Date.now();
  frames++;
  if (now - fpsAt >= 1000) {
    fps = Math.round((frames * 1000) / (now - fpsAt));
    const facts = [`${fps} fps`, `paint ${paintMax} ms`];
    const stat = system.readFile?.("/proc/stat")?.split("\n")[0].trim().split(/\s+/).slice(1).map(Number);
    if (stat?.length > 4) {
      const total = stat.reduce((n, v) => n + v, 0), idle = stat[3] + stat[4];
      if (cpuTotal && total > cpuTotal) facts.push(`cpu ${Math.round(100 * (1 - (idle - cpuIdle) / (total - cpuTotal)))}%`);
      cpuTotal = total; cpuIdle = idle;
    }
    if (heatZone === undefined) {
      heatZone = null;
      for (let z = 0; z < 8 && heatZone === null; z++) if (system.readFile?.(`/sys/class/thermal/thermal_zone${z}/type`)?.includes("x86_pkg_temp")) heatZone = z;
      for (const name of ["BAT0", "BAT1"]) if (battery === undefined && system.readFile?.(`/sys/class/power_supply/${name}/capacity`)) battery = name;
    }
    const heat = heatZone === null ? NaN : parseInt(system.readFile?.(`/sys/class/thermal/thermal_zone${heatZone}/temp`));
    if (heat > 0) facts.push(`${Math.round(heat / 1000)}\u00b0C`);
    if (battery) {
      const at = `/sys/class/power_supply/${battery}/`;
      const watts = parseInt(system.readFile?.(at + "power_now")) / 1e6, full = parseInt(system.readFile?.(at + "capacity"));
      facts.push(watts > 0 ? `${watts.toFixed(1)} W` : "mains");
      if (full >= 0) facts.push(`bat ${full}%`);
    }
    profile = facts.join("  ");
    frames = 0; fpsAt = now; paintMax = 0;
  }
  if (profile) {
    if (oy < 10) ink(0, 0, 0).box(0, 0, profile.length * 6 + 8, 11);
    ink(120, 200, 140).write(profile, { x: 4, y: 1, font: "font_1", size: 1 });
  }
  paintMax = Math.max(paintMax, Date.now() - began);

  // The cursor: a block in the prompt's pink, the glyph under it in white.
  if (pty.cursorVisible !== false && (blink >> 5) % 2 === 0) {
    const cx = pty.cursorX || 0, cy = pty.cursorY || 0;
    if (cx < pc && cy < pr) {
      ink(CURSOR[0], CURSOR[1], CURSOR[2]);
      box(ox + cx * cw, oy + cy * ch, cw, ch);
      const cp = g[(cy * pc + cx) * CELL];
      if (cp > 32 && inFont(cp)) {
        ink(TEXT[0], TEXT[1], TEXT[2]);
        opts.x = ox + cx * cw;
        opts.y = oy + cy * ch;
        write(String.fromCodePoint(cp), opts);
      }
    }
  }
}

const SHIFTED = {
  "1": "!", "2": "@", "3": "#", "4": "$", "5": "%", "6": "^", "7": "&", "8": "*", "9": "(", "0": ")",
  "-": "_", "=": "+", "[": "{", "]": "}", "\\": "|", ";": ":", "'": '"', ",": "<", ".": ">", "/": "?", "`": "~",
};

const KEYS = {
  arrowup: "\x1b[A", arrowdown: "\x1b[B", arrowright: "\x1b[C", arrowleft: "\x1b[D",
  home: "\x1b[H", end: "\x1b[F", pageup: "\x1b[5~", pagedown: "\x1b[6~", insert: "\x1b[2~", delete: "\x1b[3~",
  enter: "\r", return: "\r", backspace: "\x7f", tab: "\t", escape: "\x1b", space: " ",
  f1: "\x1bOP", f2: "\x1bOQ", f3: "\x1bOR", f4: "\x1bOS", f5: "\x1b[15~", f6: "\x1b[17~",
  f7: "\x1b[18~", f8: "\x1b[19~", f9: "\x1b[20~", f10: "\x1b[21~", f11: "\x1b[23~", f12: "\x1b[24~",
};

function act({ event: e, system }) {
  if (e.is("keyboard:down:shift")) { shift = true; return; }
  if (e.is("keyboard:up:shift")) { shift = false; return; }
  if (e.is("keyboard:down:control")) { ctrl = true; return; }
  if (e.is("keyboard:up:control")) { ctrl = false; return; }
  if (e.is("keyboard:down:alt")) { alt = true; return; }
  if (e.is("keyboard:up:alt")) { alt = false; return; }
  if (!e.is("keyboard:down")) return;
  const key = e.key;
  if (!key) return;

  if (!system.pty.active && started) {
    if (key === "escape") system.jump("prompt");
    else if (key === "enter" || key === "return") spawn(system);
    return;
  }

  // The session keeps running behind the prompt; `aesel-tui` comes back to it.
  if (key === "escape" && ctrl) { system.jump("prompt"); return; }

  let out = null;
  if (ctrl && key.length === 1) {
    const code = key.toLowerCase().charCodeAt(0);
    if (code >= 97 && code <= 122) out = String.fromCharCode(code - 96);
    else if (key === "[") out = "\x1b";
    else if (key === "\\") out = "\x1c";
  } else if (key === "tab" && shift) out = "\x1b[Z";
  else if (KEYS[key]) out = KEYS[key];
  else if (key.length === 1) out = shift ? SHIFTED[key] || key.toUpperCase() : key;
  if (out === null) return;
  system.pty.write(alt && out !== "\x1b" ? "\x1b" + out : out);
  blink = 0;
}

// The child is the runtime's, not the piece's: leaving keeps the session.
function leave() {}

export { boot, paint, act, leave };
