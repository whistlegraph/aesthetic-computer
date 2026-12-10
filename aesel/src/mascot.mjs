// aesel, the donkey at the easel.
//
// The terminal uses an ASCII version of the pixel-art donkey mascot. He walks in from the left
// edge when a session opens, waves once he arrives, and then stands in the
// bottom-left corner for the rest of the session — the opposite corner from
// the QR code, which owns the right.
//
// Everything here is pure. A caller asks what the guy looks like at a given
// number of milliseconds and gets back lines; nothing schedules, nothing draws,
// and nothing reads a clock. That keeps him testable frame by frame and keeps
// the decision about how often to repaint with the interface that owns the
// screen.

import { TV_CHANNEL } from "./tv-channel.mjs";

export const MASCOT_WIDTH = 28;
export const MASCOT_HEIGHT = 8;

// aesel painting at an easel. Fixed cells keep the canvas and hooves planted.
const stand = [
  "   /\\ /\\             /\\",
  "  ( o o )           /  \\",
  "  /  ^  \\    __    /----\\",
  "  \\_____/---/ /-->| *  |",
  "   /|     |/      |____|",
  "  / |_____|         ||",
  "    / / \\ \\        /  \\",
  "   /_/   \\_\\      /____\\",
];
const pose = (changes={}) => stand.map((line,i)=>(changes[i]??line).padEnd(MASCOT_WIDTH));
const POSES = {
  stand: pose(),
  step: pose({6:"     /|  |\\        /  \\",7:"    /_|  |_\\      /____\\"}),
  wave: pose({0:"   /\\ //             /\\",3:"  \\_____/---/ /--> | *  |"}),
  blink: pose({1:"  ( - - )           /  \\"}),
};
const ONE_ROW = {stand:"//(o.o)>",work:["//(o.o)>","//(o.o)>","\\\\(o.o)>","//(^.^)>","//(o.o)>","//(-.-)>"]};
export const MASCOT_ROW_WIDTH = 8;

// How fast he dances. Slow enough not to strobe beside text someone is
// reading, fast enough to read as motion rather than a glitch.
const DANCE_MS = 320;

// The one-row guy. `busy` is the only input that changes him: standing when it
// is your turn, dancing while the machine has the floor.
export function mascotRow(elapsed = 0, busy = false) {
  if (!busy) return ONE_ROW.stand;
  const ms = Math.max(0, Number(elapsed) || 0);
  return ONE_ROW.work[Math.floor(ms / DANCE_MS) % ONE_ROW.work.length];
}

// When the footer next needs repainting. Standing costs nothing — the answer
// is null, and the caller can stop asking.
export function mascotRowNextFrameIn(elapsed = 0, busy = false) {
  if (!busy) return null;
  const ms = Math.max(0, Number(elapsed) || 0);
  return DANCE_MS - (ms % DANCE_MS);
}

// Milliseconds. The walk is brisk enough that nobody waits for it and slow
// enough to read as walking; the wave lands after he stops, because waving
// mid-stride looks like falling over.
const STEP_MS = 160;
const WALK_MS = 1120;
const WAVE_MS = 720;
const BLINK_EVERY_MS = 5200;
const BLINK_MS = 140;

// Where he comes to rest, in columns from the left edge of the frame. One
// column of margin so he is not welded to the border.
export const MASCOT_REST_X = 1;

// How far off the left edge he starts. He walks in from outside the frame
// rather than fading in, so the first thing the interface does is move.
const ENTER_X = -MASCOT_WIDTH;

function lerp(from, to, t) {
  return Math.round(from + (to - from) * t);
}

// The whole performance as a function of time. `elapsed` is milliseconds since
// the session opened.
export function mascotAt(elapsed = 0) {
  const ms = Math.max(0, Number(elapsed) || 0);

  if (ms < WALK_MS) {
    const t = ms / WALK_MS;
    return {
      phase: "walking",
      x: lerp(ENTER_X, MASCOT_REST_X, t),
      // Alternating stride. Two poses is enough: the eye fills in the rest.
      lines: Math.floor(ms / STEP_MS) % 2 ? POSES.step : POSES.stand,
    };
  }

  if (ms < WALK_MS + WAVE_MS) {
    const beat = Math.floor((ms - WALK_MS) / (WAVE_MS / 3)) % 2;
    return {
      phase: "waving",
      x: MASCOT_REST_X,
      lines: beat ? POSES.wave : POSES.stand,
    };
  }

  // Standing, with a blink often enough to notice and rarely enough to ignore.
  const since = (ms - WALK_MS - WAVE_MS) % BLINK_EVERY_MS;
  return {
    phase: "idle",
    x: MASCOT_REST_X,
    lines: since < BLINK_MS ? POSES.blink : POSES.stand,
  };
}

// When the entrance is over and he is simply standing there.
export const MASCOT_SETTLED_MS = WALK_MS + WAVE_MS;

// True while the guy is still doing something worth repainting for. Once he is
// standing, the interface only needs to repaint him on the blink, so the caller
// can drop from an animation timer to a lazy one.
export function mascotIsAnimating(elapsed = 0) {
  return (Number(elapsed) || 0) < MASCOT_SETTLED_MS;
}

// When the caller should next repaint, in milliseconds from `elapsed`. During
// the walk that is the next stride; afterwards it is the next blink edge, which
// is seconds away — so an idle session costs two repaints per blink rather than
// a frame timer running forever.
export function mascotNextFrameIn(elapsed = 0) {
  const ms = Math.max(0, Number(elapsed) || 0);
  if (ms < WALK_MS) return STEP_MS - (ms % STEP_MS);
  if (ms < WALK_MS + WAVE_MS) {
    const unit = WAVE_MS / 3;
    return unit - ((ms - WALK_MS) % unit);
  }
  const since = (ms - WALK_MS - WAVE_MS) % BLINK_EVERY_MS;
  return since < BLINK_MS ? BLINK_MS - since : BLINK_EVERY_MS - since;
}

// The sprite as rows of {text, tone} so the renderer can paint the ears in
// pink and the body in the interface's soft purple without this module
// knowing anything about colour.
export function mascotRows(elapsed = 0) {
  const { lines, x, phase } = mascotAt(elapsed);
  return {
    phase,
    x,
    rows: lines.map((text, index) => ({
      text,
      // Row zero carries the head, which is the mark itself.
      tone: index === 0 ? "handle" : "soft",
    })),
  };
}

// The letterhead donkey: a silhouette in quadrant blocks, after Claude Code's
// crab, painting at his easel. Each text cell is 2x2 pixels. Every edge inside
// the shape falls on a cell boundary, since a half cell meeting a full one of
// the same ink leaves a hairline; feet sit on their own row. The eye is a
// black glyph on a fur background, like the crab's. A dot is clear.
export const TILE = [
  "..............X.X.....KKKKKKKKKK..",
  "..............X.X.....KXXXXXXXXK..",
  "..............XXXXXX..KXXXXXXXXK..",
  "..............XEXXXX..KXXXXXXXXK..",
  "...XXXXXXXXXXXXXX.....KXXXXXXXXK..",
  "...XXXXXXXXXXXXXX.....KKKKKKKKKK..",
  "..X.XXXXXXXXXXXXX.......K....K....",
  "....XXXXXXXXXXXXX......K......K...",
  "....X.X.......X.X......K......K...",
  "..................................",
];
// K is the frame of the canvas on his easel, the prompt block's pink, round a
// screen of his own fur, so the easel reads as a little television. The frame
// is half a cell wide, so its cells hold two inks, as the eye's does.
export const TILE_INKS = { X: [120, 112, 165], E: [0, 0, 0], K: [200, 30, 100] };

// The welcome letterhead moves. His ears flap now and then, his tail wags, his
// legs step in place, and the canvas on his easel is a television playing a
// KidLisp piece (tv-channel.mjs, baked by bin/tv-channel.mjs). Everything keeps
// one clock, LETTERHEAD_FRAME_MS, the channel's own frame rate; tilePixels(ms)
// is the picture at that moment: TILE's letters, moved, with the screen's
// pixels as [r, g, b]. TILE itself is him at rest, for the surfaces that draw
// him once (the sign-in door, the installer).
export const TV_SCREEN = Object.freeze({ x: 23, y: 1, width: TV_CHANNEL.width, height: TV_CHANNEL.height });
export const LETTERHEAD_FRAME_MS = Math.round(1000 / TV_CHANNEL.fps);
// Ears tipped back: each one a pixel behind where it stands.
const EARS_BACK = [[14, 0, "."], [16, 0, "."], [13, 0, "X"], [15, 0, "X"]];
// The tail's tip, down, out, up, out: a wag over four frames.
const TAIL = [[2, 6], [2, 5], [2, 4], [2, 5]];
// The feet, standing and then mid-step.
const LEGS = [[4, 6, 14, 16], [3, 7, 13, 17]];
// He has three moods, which follow the session the way Slab's menu bar
// colours follow a prox's state (render.mjs letterheadMood picks one):
//   sleep  nothing asked of him: eye shut, ears down, the set off, a z bobbing
//   think  a prompt sent and nothing back yet: eye open, ears twitching, dots
//   tv     work under way: the set plays, his tail wags and his legs step
// Each keeps its own pace, so a sleeping donkey costs a repaint a second.
export const LETTERHEAD_PACE = Object.freeze({ sleep: 900, think: 330, tv: LETTERHEAD_FRAME_MS });
// A set that is off: the dark of the page, not his fur.
const SCREEN_OFF = [34, 27, 43];
const EYE = [15, 3];
export function tilePixels(ms = 0, mood = "tv") {
  const pace = LETTERHEAD_PACE[mood] || LETTERHEAD_FRAME_MS;
  const tick = Math.max(0, Math.floor((Number(ms) || 0) / pace));
  const grid = TILE.map((row) => [...row]);
  const earsBack = mood === "sleep" || (mood === "think" ? tick % 4 < 2 : tick % 16 === 0 || tick % 16 === 2);
  if (earsBack) for (const [x, y, p] of EARS_BACK) grid[y][x] = p;
  if (mood === "sleep") grid[EYE[1]][EYE[0]] = "X";
  if (mood === "tv") {
    grid[6][2] = ".";
    const [tx, ty] = TAIL[tick % TAIL.length];
    grid[ty][tx] = "X";
    for (const x of LEGS[0]) grid[8][x] = ".";
    for (const x of LEGS[Math.floor(tick / 3) % 2]) grid[8][x] = "X";
  }
  const frame = mood === "tv" ? TV_CHANNEL.frames[tick % TV_CHANNEL.frames.length] : null;
  for (let y = 0; y < TV_SCREEN.height; y++) {
    for (let x = 0; x < TV_SCREEN.width; x++) {
      const at = (y * TV_SCREEN.width + x) * 6;
      grid[TV_SCREEN.y + y][TV_SCREEN.x + x] = frame ? [0, 2, 4].map((o) => parseInt(frame.slice(at + o, at + o + 2), 16)) : SCREEN_OFF;
    }
  }
  return grid;
}

// What floats over his head, as text in the two clear cells there (columns 9
// and 10 of the letterhead's first row): a z rising while he sleeps, dots
// while he thinks, nothing while the set is on.
export function tileThought(ms = 0, mood = "tv") {
  const tick = Math.max(0, Math.floor((Number(ms) || 0) / (LETTERHEAD_PACE[mood] || LETTERHEAD_FRAME_MS)));
  if (mood === "sleep") return tick % 2 ? [" ", "Z"] : ["z", " "];
  if (mood === "think") return [["·", " "], ["·", "·"], ["·", "·"], [" ", " "]][tick % 4];
  return null;
}

// A pixel is a tile ink (a TILE_INKS letter) or, on the easel's television,
// an [r, g, b]; the second is keyed "#rrggbb" so the two compare alike.
const QUADRANTS = " ▘▝▀▖▌▞▛▗▚▐▜▄▙▟█";
export const pixelKey = (p) => typeof p === "string" ? p : `#${p.map((v) => v.toString(16).padStart(2, "0")).join("")}`;
export const keyRGB = (key) => TILE_INKS[key] || [1, 3, 5].map((i) => parseInt(key.slice(i, i + 2), 16));
const apart = (a, b) => (a[0] - b[0]) ** 2 + (a[1] - b[1]) ** 2 + (a[2] - b[2]) ** 2;
const meanKey = (keys) => pixelKey([0, 1, 2].map((c) => Math.round(keys.reduce((sum, k) => sum + keyRGB(k)[c], 0) / keys.length)));
// A cell shows two inks at most. The tile's own inks stay as they are; where
// the television's colours make more than two, they fold: into one beside the
// frame, into two inside the screen (the pair furthest apart, each pixel to
// the nearer, each side its mean).
function twoInks(keys) {
  const inks = [...new Set(keys.filter((k) => k !== "."))];
  if (inks.length <= 2) return keys;
  const screen = keys.filter((k) => k.startsWith("#"));
  if (inks.some((k) => !k.startsWith("#"))) { const one = meanKey(screen); return keys.map((k) => k.startsWith("#") ? one : k); }
  let a = inks[0], b = inks[1], far = -1;
  for (const p of inks) for (const q of inks) if (apart(keyRGB(p), keyRGB(q)) > far) { far = apart(keyRGB(p), keyRGB(q)); a = p; b = q; }
  const near = keys.map((k) => apart(keyRGB(k), keyRGB(a)) <= apart(keyRGB(k), keyRGB(b)));
  const first = meanKey(keys.filter((_, i) => near[i])), second = meanKey(keys.filter((_, i) => !near[i]));
  return keys.map((_, i) => near[i] ? first : second);
}

// One cell: four pixels (top-left, top-right, bottom-left, bottom-right) as
// {glyph, ink, under}, where ink and under are pixel keys (keyRGB gives their
// colour) and under is null where the page shows. At most two inks: the
// glyph's, and, when no pixel is clear, a second as its background. The eye
// is the glyph drawn on fur, so wherever the glyph falls short, fur shows. A
// solid block glyph leaves hairline seams; backed by its own ink they vanish.
// Without colour the screen counts as fur, as at rest.
export function cellOf(pixels, color = true) {
  const keys = color ? twoInks(pixels.map(pixelKey)) : pixels.map((p) => typeof p === "string" ? p : "X");
  const inks = [...new Set(keys.filter((p) => p !== "."))];
  const ink = inks.includes("E") ? "E" : inks[0] || null;
  const glyph = QUADRANTS[keys.reduce((mask, p, i) => mask | (p === ink ? 1 << i : 0), 0)];
  const other = ink && !keys.includes(".") && inks.find((p) => p !== ink);
  return { glyph, ink, under: other || (glyph === "█" ? ink : null) };
}

// The letterhead as cells, for whatever draws him outside the TUI's frame (the
// sign-in gate; aesel.sh's copy is checked against this; site-installer.mjs
// draws the installer's playing frames from tilePixels this way): rows of
// cellOf, 2x2 pixels to a cell.
export function tileCells(grid = TILE) {
  const rows = [];
  for (let y = 0; y < grid.length; y += 2) {
    const row = [];
    for (let x = 0; x < grid[y].length; x += 2) row.push(cellOf([grid[y][x], grid[y][x + 1], grid[y + 1][x], grid[y + 1][x + 1]]));
    rows.push(row);
  }
  return rows;
}
