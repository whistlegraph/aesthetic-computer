// AC Toons 02 · Woof Bark
//
// Cast and lines come out of @jeffrey's notebooks. The one-eyed spotted animal
// on stilt legs with a pink mohawk stands beside the question "how much bark
// would a woof bark bark if a woof bark could bark woof". The Dalmation Cat is
// the 2008 jumping one with the zigzag tail. The daisy says what the dog on
// the candy-factory page says, the sun gives the advice from the smelliest
// socks page, and Little Miss What signs off as she does on hers.
//
// This file builds the toon as data. Run it to write the portable file and
// the module the piece loads:  node toons/episodes/woofbark.mjs
// Lines that have been recorded (toons/takes.mjs) are spoken; the rest are
// played as notes, one for each syllable, until they are.
import { writeFileSync, mkdirSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { say } from "../../system/public/aesthetic.computer/lib/toon-voice.mjs";
import { schedule } from "../../system/public/aesthetic.computer/lib/toon-marks.mjs";
import { clip, pack, rate } from "../voices.mjs";

const { sin, cos, PI, round } = Math;
const fps = 24;

const palette = {
  ink: "#191835", milk: "#fffef4", paper: "#fff6df", gold: "#ffdc31", orange: "#ff953d", red: "#ff4054",
  pink: "#ff90b0", hot: "#ff3fa4", blue: "#3257ec", sky: "#9be9ff", mint: "#88dfbf", teal: "#339e9c",
  peach: "#ffcb91", lilac: "#b79bf0", grape: "#7a4be0", leaf: "#37b24d", maw: "#5b1030", pale: "#f3e8ff",
};

// ── Symbols ────────────────────────────────────────────────────────────────
const outlined = (d, tint, wide = 8) => [{ d, fill: null, width: wide + 8 }, { d, fill: null, line: tint, width: wide }];

const symbols = {
  // One mouth for everybody. The actor's `set.mouth` picks which is showing.
  mouth: { pivot: [0, 0], parts: [
    { d: "M-14 -2 Q0 10 14 -2", fill: null, if: { mouth: "rest" } },
    { d: "M-13 6 Q0 -8 13 6", fill: null, if: { mouth: "sad" } },
    { d: "M-15 -6 Q0 -12 15 -6 Q13 16 0 17 Q-13 16 -15 -6Z", fill: "maw", width: 4.5, if: { mouth: "A" } },
    { d: "M-8 10 Q0 3 8 10 Q4 16 0 16 Q-4 16 -8 10Z", fill: "red", line: null, if: { mouth: "A" } },
    { d: "M-17 -4 L17 -4 Q14 10 0 10 Q-14 10 -17 -4Z", fill: "milk", width: 4.5, if: { mouth: "E" } },
    { d: "M-15 2 L15 2", fill: null, width: 2.5, if: { mouth: "E" } },
    { oval: [0, 2, 8, 10], fill: "maw", width: 4.5, if: { mouth: "O" } },
    { d: "M-12 -1 L12 -1 L10 7 L-10 7Z", fill: "milk", width: 4.5, if: { mouth: "F" } },
    { oval: [0, 8, 21, 27], fill: "maw", width: 5.5, if: { mouth: "woof" } },
    { d: "M-12 20 Q0 6 12 20 Q8 33 0 34 Q-8 33 -12 20Z", fill: "red", line: null, if: { mouth: "woof" } },
  ] },
  pupil: { pivot: [0, 0], parts: [
    { oval: [0, 0, 5, 7], fill: "ink", line: null },
    { oval: [1.6, -2.6, 1.7, 2.1], fill: "milk", line: null },
  ] },
  eye: { pivot: [0, 0], parts: [
    { oval: [0, 0, 10, 13], fill: "milk", width: 4, if: { eyes: ["rest", "wide", "sad"] } },
    { use: "pupil", as: "pupil", at: [0, 1], if: { eyes: ["rest", "wide", "sad"] } },
    { d: "M-12 -10 L10 -15", fill: null, width: 4, if: { eyes: "sad" } },
    { d: "M-10 3 Q0 -8 10 3", fill: null, width: 4.5, if: { eyes: ["blink", "happy"] } },
    { d: "M-8 -7 L8 7 M8 -7 L-8 7", fill: null, width: 4.5, if: { eyes: "out" } },
  ] },
  iris: { pivot: [0, 0], parts: [
    { oval: [0, 0, 17, 17], fill: "blue", width: 4 },
    { oval: [0, 0, 8, 8], fill: "ink", line: null },
    { oval: [4, -5, 3.5, 3.5], fill: "milk", line: null },
  ] },
  bigeye: { pivot: [0, 0], parts: [
    { oval: [0, 0, 34, 30], fill: "milk", width: 6, if: { eyes: ["rest", "sad"] } },
    { oval: [0, 0, 39, 38], fill: "milk", width: 6, if: { eyes: "wide" } },
    { use: "iris", as: "pupil", at: [0, 0], if: { eyes: ["rest", "wide", "sad"] } },
    { d: "M-34 -8 Q0 -30 34 -8 L34 -30 L-34 -30Z", fill: "peach", line: null, if: { eyes: "sad" } },
    { d: "M-34 -8 Q0 -26 34 -8", fill: null, width: 6, if: { eyes: "sad" } },
    { d: "M-33 4 Q0 -18 33 4", fill: null, width: 7, if: { eyes: ["blink", "happy"] } },
    { d: "M-30 -2 L-40 -14 M-14 -9 L-18 -24 M4 -11 L6 -26 M22 -6 L30 -19", fill: null, width: 4, if: { eyes: ["blink", "happy"] } },
  ] },

  rays: { pivot: [0, 0], parts: [{
    d: Array.from({ length: 11 }, (_, i) => {
      const a = i * 2 * PI / 11, near = 60, far = 84 + (i % 2) * 12;
      return `M${round(near * cos(a))} ${round(near * sin(a))} L${round(far * cos(a))} ${round(far * sin(a))}`;
    }).join(" "), fill: null, line: "orange", width: 8,
  }] },
  sun: { pivot: [0, 0], talk: [0, -62], eye: [0, -9], gaze: 3, parts: [
    { use: "rays", as: "rays", at: [0, 0] },
    { oval: [0, 0, 46, 46], fill: "gold", width: 6 },
    { oval: [-26, 12, 9, 6], fill: "orange", line: null, alpha: 0.7 },
    { oval: [26, 12, 9, 6], fill: "orange", line: null, alpha: 0.7 },
    { use: "eye", at: [-16, -9], scale: 0.82 },
    { use: "eye", at: [16, -9], scale: 0.82 },
    { use: "mouth", as: "mouth", at: [0, 16], scale: 0.9 },
  ] },

  cattail: { pivot: [0, 0], parts: outlined("M0 0 L26 -22 L12 -44 L40 -62 L26 -86 L52 -102", "gold") },
  cathead: { pivot: [0, 0], parts: [
    { d: "M-48 -42 L-58 -98 L-12 -70Z", fill: "milk", width: 6 },
    { d: "M48 -42 L58 -98 L12 -70Z", fill: "ink", width: 6 },
    { d: "M-44 -58 L-50 -84 L-26 -70Z", fill: "pink", line: null },
    { oval: [0, -36, 57, 48], fill: "milk", width: 6 },
    { oval: [23, -46, 22, 23, 0.2], fill: "ink", line: null },
    { use: "eye", at: [-21, -45] },
    { use: "eye", at: [22, -45] },
    { d: "M-30 -18 L-70 -26 M-30 -11 L-68 -4 M30 -18 L70 -26 M30 -11 L68 -4", fill: null, width: 3 },
    { d: "M-7 -25 L7 -25 L0 -16Z", fill: "pink", width: 3.5 },
    { d: "M-7 -7 L-8 13 Q0 22 8 13 L7 -7Z", fill: "red", width: 4, if: { mouth: "rest" } },
    { use: "mouth", as: "mouth", at: [0, -8], scale: 0.8 },
  ] },
  cat: { pivot: [0, 0], talk: [0, -150], eye: [0, -173], gaze: 3.5, parts: [
    { use: "cattail", as: "tail", at: [44, -22] },
    { d: "M-56 0 C-86 -70 -46 -138 0 -140 C46 -138 86 -70 56 0Z", fill: "milk", width: 6 },
    { oval: [-28, -52, 11, 15, 0.3], fill: "ink", line: null },
    { oval: [24, -86, 13, 10, -0.2], fill: "ink", line: null },
    { oval: [32, -32, 9, 12], fill: "ink", line: null },
    { oval: [-10, -108, 8, 6], fill: "ink", line: null },
    { d: "M-20 -64 L-22 -6 M20 -64 L22 -6", fill: null, width: 5 },
    { oval: [-25, -4, 16, 10], fill: "milk", width: 5 },
    { oval: [25, -4, 16, 10], fill: "milk", width: 5 },
    { use: "cathead", as: "head", at: [0, -128] },
  ] },

  mohawk: { pivot: [0, 0], parts: [
    { d: "M-36 2 L-31 -46 L-20 -8 L-12 -60 L-2 -10 L8 -66 L16 -8 L27 -50 L36 2Z", fill: "hot", width: 5.5 },
  ] },
  woofhead: { pivot: [0, 0], talk: [0, -44], parts: [
    { d: "M-38 -150 Q-86 -180 -126 -150 Q-86 -128 -38 -134Z", fill: "pink", width: 6 },
    { d: "M38 -150 Q86 -180 126 -150 Q86 -128 38 -134Z", fill: "pink", width: 6 },
    { use: "mohawk", as: "mohawk", at: [0, -192] },
    { d: "M-40 8 L-40 -166 Q-40 -196 0 -196 Q40 -196 40 -166 L40 8 Q0 20 -40 8Z", fill: "peach", width: 6 },
    // In a close shot the neck runs on out of the frame, however tall the screen is.
    { d: "M-37 -12 L37 -12 L37 700 L-37 700Z", fill: "peach", line: null, if: { neck: "long" } },
    { d: "M-40 -4 L-40 700 M40 -4 L40 700", fill: null, width: 6, if: { neck: "long" } },
    { use: "bigeye", as: "eye", at: [0, -140] },
    { d: "M-17 -92 Q0 -105 17 -92 Q15 -71 0 -69 Q-15 -71 -17 -92Z", fill: "pink", width: 5 },
    { oval: [-6, -82, 2.6, 4.2], fill: "ink", line: null },
    { oval: [6, -82, 2.6, 4.2], fill: "ink", line: null },
    { use: "mouth", as: "mouth", at: [0, -44] },
  ] },
  stilt: { pivot: [0, 0], parts: [{ d: "M0 0 L-9 76 L-2 150 L-20 150", fill: null, width: 7.5 }] },
  woofbark: { pivot: [0, 0], talk: [-64, -330], eye: [-64, -376], gaze: 9, parts: [
    { use: "stilt", as: "leg1", at: [-78, -150] }, { use: "stilt", as: "leg2", at: [-34, -146] },
    { use: "stilt", as: "leg3", at: [36, -146] }, { use: "stilt", as: "leg4", at: [82, -150] },
    { d: "M118 -200 Q152 -230 142 -264 Q128 -284 116 -262", fill: null, width: 6.5 },
    { oval: [0, -192, 126, 61], fill: "milk", width: 6 },
    { oval: [-58, -204, 24, 17, -0.2], fill: "blue", line: null },
    { oval: [30, -176, 19, 23, 0.3], fill: "blue", line: null },
    { oval: [78, -214, 17, 12], fill: "blue", line: null },
    { oval: [-4, -232, 13, 9], fill: "blue", line: null },
    { oval: [-94, -172, 11, 13], fill: "blue", line: null },
    { oval: [64, -158, 10, 8], fill: "blue", line: null },
    { use: "woofhead", as: "head", at: [-64, -236] },
  ] },

  petals: { pivot: [0, 0], parts: Array.from({ length: 8 }, (_, i) => {
    const a = i * PI / 4;
    return { oval: [round(46 * cos(a)), round(46 * sin(a)), 27, 15, a], fill: i % 2 ? "pink" : "milk", width: 5 };
  }) },
  tear: { pivot: [0, 0], parts: [{ d: "M0 -12 Q9 4 0 9 Q-9 4 0 -12Z", fill: "sky", width: 3.5 }] },
  bloom: { pivot: [0, 0], parts: [
    { use: "petals", as: "petals", at: [0, 0] },
    { oval: [0, 0, 30, 30], fill: "gold", width: 5.5 },
    { use: "eye", at: [-11, -6], scale: 0.72 },
    { use: "eye", at: [11, -6], scale: 0.72 },
    { use: "mouth", as: "mouth", at: [0, 13], scale: 0.62 },
    { use: "tear", as: "tear", at: [-16, 14], if: { mood: "sad" } },
    { use: "tear", as: "tear", at: [17, 20], if: { mood: "sad" } },
  ] },
  daisy: { pivot: [0, 0], talk: [0, -170], eye: [0, -176], gaze: 3, parts: [
    ...outlined("M0 0 Q-12 -70 0 -150", "leaf").map(p => ({ ...p, if: { mood: "rest" } })),
    ...outlined("M0 0 Q-16 -84 22 -122 Q40 -134 50 -112", "leaf").map(p => ({ ...p, if: { mood: "sad" } })),
    { d: "M-2 -56 Q-40 -88 -54 -60 Q-34 -42 -2 -56Z", fill: "leaf", width: 5 },
    { use: "bloom", as: "bloom", at: [0, -170] },
  ] },

  antlegs: { pivot: [0, 0], parts: [{ d: "M-12 0 L-18 8 M10 0 L16 8", fill: null, width: 3.5 }] },
  antleg: { pivot: [0, 0], parts: [{ d: "M-1 0 L-4 8 M-22 0 L-26 8", fill: null, width: 3.5 }] },
  ant: { pivot: [0, 0], parts: [
    { use: "antlegs", as: "al1", at: [0, -8] }, { use: "antleg", as: "al2", at: [0, -8] },
    { d: "M16 -21 L23 -31 M12 -22 L11 -33", fill: null, width: 3 },
    { oval: [-13, -13, 10, 8], fill: "ink", line: null },
    { oval: [1, -13, 6, 6], fill: "ink", line: null },
    { oval: [13, -15, 7, 7], fill: "ink", line: null },
    { oval: [15, -16, 2.2, 2.2], fill: "milk", line: null },
  ] },

  misswhat: { pivot: [0, 0], talk: [0, -180], parts: [
    { d: "M-78 0 L-8 -146 L8 -146 L78 0Z", fill: "lilac", width: 6 },
    { text: "?", at: [0, -30], size: 62, weight: 0.17 },
    { d: "M-6 -236 Q-36 -272 0 -280 Q34 -280 24 -252 Q16 -238 4 -246", fill: null, line: "grape", width: 8 },
    { oval: [0, -180, 62, 58], fill: "pale", line: "grape", width: 7 },
    { oval: [-38, -164, 10, 7], fill: "pink", line: null },
    { oval: [38, -164, 10, 7], fill: "pink", line: null },
    { d: "M-34 -206 L-40 -216 M-24 -210 L-26 -222 M34 -206 L40 -216 M24 -210 L26 -222", fill: null, width: 3.5 },
    { use: "eye", at: [-22, -188] },
    { use: "eye", at: [22, -188] },
    { use: "mouth", as: "mouth", at: [0, -152], scale: 0.85 },
  ] },

  tuft: { pivot: [0, 0], parts: [{ d: "M-16 0 L-9 -19 L-2 0 L6 -24 L13 0", fill: null, line: "teal", width: 5 }] },
  spark: { pivot: [0, 0], parts: [{ d: "M0 -24 Q3 -4 18 -2 Q4 2 1 22 Q-3 3 -19 1 Q-3 -5 0 -24Z", fill: "gold", width: 3.5 }] },
  spiral: { pivot: [0, 0], parts: [{
    d: "M0 0 " + Array.from({ length: 26 }, (_, i) => `L${round(i * 1.5 * cos(i * 0.6))} ${round(i * 1.5 * sin(i * 0.6))}`).join(" "),
    fill: null, line: "hot", width: 5,
  }] },
  title: { pivot: [0, 0], parts: [
    { text: "WOOF", at: [0, 0], size: 124, colors: ["hot", "gold", "sky", "orange"], bounce: 0.34, seed: 3 },
    { text: "BARK", at: [0, 150], size: 124, colors: ["mint", "red", "lilac", "gold"], bounce: 0.34, seed: 8 },
  ] },
  stamp: { pivot: [0, 0], parts: [
    { d: "M-146 -34 L146 -34 L146 12 L-146 12Z", fill: "gold", line: null },
    { text: "AC TOONS 02", at: [0, 2], size: 28, weight: 0.13 },
  ] },
};

// The bark is a drawing. Stroke by stroke it is the daisy, in the daisy's own
// measurements, so the finished marks can hand over to the character.
function barkmark() {
  const parts = [];
  let clock = 0;
  const stroke = (points, ms, look) => {
    parts.push({ ...look, marks: points.map(([x, y], i) => [round(x * 10) / 10, round(y * 10) / 10, 0.6, round(clock + ms * i / (points.length - 1))]) });
    clock += ms + 90;
  };
  const stem = Array.from({ length: 12 }, (_, i) => { const t = i / 11; return [-12 * 4 * t * (1 - t) * 0.5, -150 * t]; });
  stroke(stem, 420, { color: palette.ink, width: 16 });
  stroke(stem, 260, { color: palette.leaf, width: 8 });
  stroke([[-2, -56], [-22, -76], [-42, -78], [-54, -60], [-38, -47], [-18, -50], [-2, -56]], 380, { color: palette.ink, width: 5, fill: palette.leaf });
  for (let i = 0; i < 8; i++) {
    const a = i * PI / 4, cx = 46 * cos(a), cy = -170 + 46 * sin(a);
    const loop = Array.from({ length: 15 }, (_, k) => {
      const t = k * 2 * PI / 14 + PI, x = 27 * cos(t), y = 15 * sin(t);
      return [cx + x * cos(a) - y * sin(a), cy + x * sin(a) + y * cos(a)];
    });
    stroke(loop, 250, { color: palette.ink, width: 5, fill: i % 2 ? palette.pink : palette.milk });
  }
  stroke(Array.from({ length: 23 }, (_, k) => [30 * cos(k * 2 * PI / 22 - PI / 2), -170 + 30 * sin(k * 2 * PI / 22 - PI / 2)]), 420,
    { color: palette.ink, width: 5.5, fill: palette.gold });
  stroke(Array.from({ length: 30 }, (_, k) => [k * 0.72 * cos(k * 0.62), -170 + k * 0.72 * sin(k * 0.62)]), 620, { color: palette.hot, width: 4.5 });
  return { pivot: [0, 0], parts };
}
symbols.barkmark = barkmark();

// What comes out of the mouth first: a loose line across the whole frame.
symbols.barkline = { pivot: [0, 0], parts: [
  ...[[palette.ink, 17], [palette.gold, 9]].map(([color, width]) => ({ color, width, marks:
    Array.from({ length: 46 }, (_, i) => {
      const t = i / 45, swing = 96 * sin(t * PI * 5) * (0.25 + t);
      return [t * 30 + swing, -t * 560 - 30 * sin(t * PI * 2), 0.6, round(t * 900)];
    }) })),
] };

// ── Script ─────────────────────────────────────────────────────────────────
// Stock voices from AC's `say`. `text` is what the actor is asked to read,
// `says` what goes up in the bubble. A line with `from` reuses another line's
// recording at its own speed. Record with: node toons/takes.mjs woofbark --take
const actors = { jessica: "cgSgspJ2msm6clMCkdW9", callum: "N2lVS1w4EtoT3dr4eOWO", liam: "TX3LPaxmHKxFdv7VOQHJ",
  laura: "FGY2WhTYpPnrIDTdsKH5", eric: "cjVigY5qzO86Huf0OWal" };
const child = "I'm just a child.";
export const script = [
  { name: "ask", who: "cat", voice: actors.jessica, speed: 1.1, says: "How much bark would a woof bark bark", text: "[curious, playful] How much bark would a woof bark bark..." },
  { name: "if", who: "cat", voice: actors.jessica, speed: 1.1, says: "if a woof bark could bark woof?", text: "[insistent, faster] ...if a woof bark could bark woof?" },
  { name: "woof2", who: "woof", voice: actors.callum, speed: 0.88, says: "Woof?", text: "[puzzled] Woof?" },
  { name: "bark", who: "woof", voice: actors.callum, speed: 0.84, says: "WOOF!", text: "[shouting at the top of his lungs] WOOOOF!" },
  { name: "child", who: "daisy", voice: actors.laura, speed: 1.2, says: child, text: "[sweetly, in a tiny voice] I'm just a child." },
  { name: "one", who: "cat", voice: actors.jessica, speed: 1.1, says: "One.", text: "[counting, pleased] One." },
  { name: "woof1", who: "woof", voice: actors.callum, speed: 0.88, says: "Woof.", text: "[deadpan] Woof." },
  { name: "more", who: "cat", voice: actors.jessica, speed: 1.1, says: "More!", text: "[greedy, delighted] More!" },
  ...[1, 1.1, 1.2, 1.32, 1.45].map((speed, i) => ({ name: "bark" + (i + 2), from: "bark", who: "woof", speed, max: 0.42, says: "Woof!" })),
  ...[1.36, 1.5, 1.1, 1.62, 1.27].map((speed, i) => ({ name: "child" + (i + 2), from: "child", who: "d" + (i + 2), speed, says: child })),
  { name: "more2", from: "more", who: "cat", speed: 1.22, says: "MORE!" },
  { name: "barkbig", from: "bark", who: "woof", speed: 0.62, says: "WOOOOF!" },
  { name: "notakid", who: "daisy", voice: actors.eric, speed: 0.86, says: "But really I'm not a kid at all.", text: "[low, world-weary] But really... I'm not a kid at all." },
  { name: "problem", who: "sun", voice: actors.liam, speed: 1, says: "If you got a problem...", text: "[cheerful announcer] If you got a problem..." },
  { name: "ants", who: "sun", voice: actors.liam, speed: 1, says: "just apply ANTS!", text: "[triumphant] just apply ANTS!" },
  { name: "barkants", who: "cat", voice: actors.jessica, speed: 1.1, says: "Bark ants!", text: "[urgent] Bark ants!" },
  { name: "barksmall", from: "bark", who: "woof", speed: 1.3, max: 0.5, says: "Woof!" },
  { name: "bye", from: "child", who: "daisy", speed: 0.7, says: child },
  { name: "askagain", from: "ask", who: "cat", speed: 1.1, words: 5, says: "How much bark would a—" },
  { name: "woof3", who: "woof", voice: actors.callum, speed: 0.88, says: "Woof.", text: "[deadpan, final] Woof." },
  { name: "tiny", from: "child", who: "tiny", speed: 1.55, says: child },
];

// ── Timeline ───────────────────────────────────────────────────────────────
// The rule of this one: whatever Woofbark barks gets drawn, and what is drawn is real.
// What a character sounds like until its line is recorded: notes for syllables.
const voices = {
  cat: { kind: "howl", pitch: 540, scale: 1.35, rasp: 0.04, pace: 4, volume: 0.5, pan: -0.3 },
  woof: { kind: "howl", pitch: 150, scale: 0.72, rasp: 0.5, pace: 7, volume: 0.7, pan: 0.28 },
  sun: { kind: "whistle", pitch: 523, pace: 4, volume: 0.34, pan: 0.4 },
  daisy: { kind: "whistle", pitch: 1175, pace: 4, volume: 0.26, range: 1.3 },
};
const code = "woofbark";
const cues = [], lines = [], shots = [], takes = {};
let now = 0;

function shot(name, build) {
  const from = now;
  const speak = (f, part, opts = {}) => {
    const line = script.find(s => s.name === part), heard = clip(code, line, fps), voice = voices[line.who] || voices.daisy;
    if (heard) {
      takes[part] = { rate, pcm: pack(heard.pcm) };
      lines.push({ f: from + f, len: heard.len, who: line.who, text: line.says, poses: heard.poses, take: part, pan: voice.pan || 0, ...opts });
      return f + heard.len;
    }
    const v = say(line.says, { f: from + f, fps, voice });
    cues.push(...v.cues);
    lines.push({ f: from + f, len: v.len, who: line.who, text: line.says, poses: v.poses, ...opts });
    return f + v.len;
  };
  const cue = (f, kind, params) => cues.push({ f: from + round(f), kind, params });
  const fx = {
    slide: (f, tone, end, seconds, volume, pan = 0, type = "sine") => cue(f, "synth", { type, tone, slide: end, duration: seconds, attack: 0.035, decay: 0.73, volume, pan }),
    air: (f, duration, volume, pan, cutoff, direction = "out") => cue(f, "breath", { duration, pressure: 0.91, cutoff, direction, volume, pan }),
    bubble: (f, radius, pan = 0) => cue(f, "bubble", { radius, rise: 0.37, volume: 0.21 / (17.2133 * 1000 * (radius / 1000) ** 1.5), pan }),
    knock(f, pitch, gain, pan = 0) {
      fx.slide(f, pitch, pitch * 0.42, 0.084, 0.24 * gain, pan);
      fx.slide(f, pitch * 2.68, pitch * 2.14, 0.037, 0.14 * gain, pan, "triangle");
      fx.air(f, 0.061, 0.31 * gain, pan, 2470);
    },
    whistle: (f, tone, end, seconds, volume = 0.3, pan = 0) => cue(f, "synth", { type: "whistle", tone, slide: end, duration: seconds, attack: 0.1, decay: 0.5, volume, pan }),
    chirp: (f, pitch, slide, count = 1, volume = 0.2, pan = 0) => cue(f, "chirp", { pitch, slide, count, rate: 12, volume, pan }),
    pop(f, pan = 0) { fx.bubble(f, 6, pan); fx.chirp(f, 1500, 2600, 2, 0.2, pan); },
    step: (f, pan = 0) => fx.slide(f, 190, 90, 0.06, 0.12, pan, "triangle"),
  };
  const built = build({ speak, cue, fx });
  now += built.len;
  shots.push({ name, ...built });
}

// The land, back to front: notebook paper for a sky, the sun's rays, clouds,
// mountains, a ridge, trees, a nearer ridge, the ground with a path across
// it. Each is a little nearer than the last, so they slide apart when the
// camera moves and go soft when it is focused somewhere else.
const sunAt = { x: 585, y: 130, scale: 0.75 };
const land = [
  { kind: "paper", depth: 0.05 },
  { kind: "rays", at: [sunAt.x, sunAt.y], color: "gold", strength: 0.1, count: 11, depth: 1 },
  { kind: "clouds", y: 96, spread: 110, count: 4, speed: 0.3, depth: 0.16 },
  { kind: "mountains", y: 436, amp: 170, step: 300, color: "lilac", depth: 0.28, seed: 5 },
  { kind: "hills", y: 438, amp: 30, wave: 430, color: "teal", depth: 0.45, seed: 3 },
  { kind: "trees", y: 468, step: 230, size: 0.8, depth: 0.7, seed: 4 },
  { kind: "hills", y: 466, amp: 10, wave: 560, color: "leaf", depth: 0.72, seed: 8 },
  { kind: "ground", y: 470, color: "mint" },
  { kind: "path", y: 470, x: 340, to: 250, wide: 110, color: "peach" },
  { kind: "grass", y: 474, height: 15, step: 21, color: "leaf", width: 2.5 },
];
const dusk = [
  { kind: "sky", colors: ["grape", "lilac", "pink", "peach", "gold"], from: 0, y: 470, depth: 0.04 },
  { kind: "stars", tints: ["milk", "gold"], count: 9, depth: 0.08, alpha: 0.8 },
  { kind: "prop", use: "sun", at: [150, 424], scale: 1.5, set: { eyes: "happy" }, depth: 0.3 },
  { kind: "clouds", y: 120, spread: 120, count: 4, speed: 0.3, color: "pink", depth: 0.16 },
  { kind: "mountains", y: 436, amp: 170, step: 300, color: "grape", snow: "pink", depth: 0.28, seed: 5 },
  { kind: "hills", y: 438, amp: 30, wave: 430, color: "grape", depth: 0.45, seed: 3 },
  { kind: "trees", y: 468, step: 230, size: 0.8, color: "teal", depth: 0.7, seed: 4 },
  { kind: "hills", y: 466, amp: 10, wave: 560, color: "teal", depth: 0.72, seed: 8 },
  { kind: "ground", y: 470, color: "mint" },
  { kind: "path", y: 470, x: 340, to: 250, wide: 110, color: "peach" },
  { kind: "grass", y: 474, height: 15, step: 21, color: "teal", width: 2.5 },
];
// Blades right under the lens: they cross the frame faster than anything and are never in focus.
const lawn = [{ kind: "grass", y: 726, height: 64, step: 34, width: 3.5, depth: 1.5, color: "leaf", seed: 2 }];
const tufts = [[-420, 520], [-250, 600], [-90, 490], [70, 500], [250, 610], [392, 486], [560, 612], [604, 500], [790, 590], [940, 500], [1120, 606]]
  .map(([x, y], i) => ({ use: "tuft", z: -1, keys: [{ f: 0, x, y, scale: 0.9 + (i % 2) * 0.3 }] }));
const sky = { id: "sun", use: "sun", z: -2, blink: [71, 9], sway: [{ part: "rays", prop: "turn", amp: 0.22, per: 64 }] };
const cat = { id: "cat", use: "cat", shadow: { size: 62 }, blink: [57, 3], look: "woof",
  sway: [{ part: "tail", prop: "turn", amp: 0.24, per: 22 }], drag: [{ part: "tail", amount: 1.4, lift: 0.6 }, { part: "head", amount: 0.3 }] };
const woof = { id: "woof", use: "woofbark", shadow: { size: 122, alpha: 0.17 }, blink: [83, 20], look: "cat",
  sway: [{ part: "mohawk", prop: "turn", amp: 0.09, per: 40 }, { part: "mohawk", prop: "sx", amp: 0.05, per: 27 }],
  drag: [{ part: "mohawk", amount: 1.6 }, { part: "head", amount: 0.5 }],
  stride: { parts: ["leg1", "leg3", "leg2", "leg4"], length: 150, amp: 0.42, bob: 9 } };
const catAt = { x: 140, y: 548, scale: 1.05 }, woofAt = { x: 510, y: 566, scale: 0.8 };
const eye = [459, 265]; // Woofbark's eye, where the close shots look.
const first = { x: 320, y: 560, scale: 1 }; // The first daisy, and what it grows into.
const giant = { x: 320, y: 560, scale: 3, parts: { bloom: { x: 50, y: 20 } } }, face = [470, 110];
const spots = [[230, 592, 0.62], [430, 598, 0.7], [44, 586, 0.56], [606, 594, 0.66], [-70, 600, 0.6]];
// The daisies that came of asking for more, as they stand once they are all up.
const garden = (key = {}) => spots.map(([x, y, scale], i) => ({ id: "d" + (i + 2), use: "daisy", z: 4, shadow: { size: 28 }, blink: [61 + i * 7, i * 11],
  sway: [{ part: "bloom", prop: "turn", amp: 0.06, per: 30 + i * 5, phase: i / 4 }], keys: [{ f: 0, x, y, scale, ...key }] }));
const night = "#6558c0";
const cut = "hold";

shot("title", ({ fx }) => {
  fx.bubble(0, 8, -0.5); fx.bubble(5, 5, 0.4); fx.slide(6, 160, 720, 0.32, 0.15);
  fx.chirp(16, 1450, 2890, 1, 0.24); fx.slide(24, 220, 110, 0.5, 0.2, 0.1, "sawtooth"); fx.bubble(34, 4, 0.2);
  return {
    len: 60,
    back: [{ kind: "burst", color: "#223cb6", flash: "blue", at: [320, 300], spin: 0.006, depth: 0.5 }],
    front: [{ kind: "confetti", count: 7, size: 1.2, speed: 6, from: 8, depth: 1.4 }],
    camera: [{ f: 0, x: 320, y: 320, zoom: 2.3, turn: -0.3 }, { f: 12, zoom: 1, turn: -0.02, ease: "back" }, { f: 60, zoom: 1.12, turn: 0.03, ease: "linear" }],
    cast: [
      { use: "title", keys: [{ f: 0, x: 320, y: 268, turn: -0.03 }] },
      { use: "stamp", keys: [{ f: 0, x: 320, y: 74, scale: 0 }, { f: 14, scale: 0 }, { f: 22, scale: 1, turn: 0.04, ease: "back" }] },
      { use: "bigeye", blink: [31, 4], keys: [{ f: 0, x: 320, y: 760, scale: 2.1 }, { f: 22, y: 760 }, { f: 34, y: 566, ease: "back", parts: { pupil: { y: -8 } } }] },
    ],
  };
});

// The cat has a question, and Woofbark walks in to be asked it.
shot("meet", ({ speak, fx }) => {
  const arrive = 34, there = 60;
  fx.slide(2, 880, 330, 1.2, 0.1, 0.3, "triangle"); fx.chirp(10, 2100, 2600, 2, 0.1, 0.4);
  for (let f = 14; f < there; f += 6) fx.step(f, 0.6 - (f - 14) / 80);
  const asked = speak(there + 6, "ask");
  const again = speak(asked + 4, "if");
  const puzzled = speak(again + 10, "woof2", { at: "bottom", linger: 8 });
  fx.knock(again + 10, 150, 1, 0.3);
  const breath = puzzled + 24, len = breath + 30;
  fx.air(breath, 1.1, 0.5, 0.3, 900, "in"); fx.slide(breath, 110, 240, 1.1, 0.12, 0.3);
  return {
    len, back: land, front: lawn, drift: 2.5,
    camera: [
      { f: 0, x: 500, y: 120, zoom: 1.4, turn: -0.04, focus: 0.25, blur: 12 }, // on the sun, the mountains sharp
      { f: arrive, x: 330, y: 330, zoom: 1, turn: 0, focus: 1, blur: 7 }, // down to the path, and the focus comes with it
      { f: there },
      { f: asked, x: 262, y: 352, zoom: 1.2, ease: "linear" }, // creeping in on the question
      { f: again, x: 236, y: 368, zoom: 1.5, turn: -0.06, blur: 11, ease: "linear" },
      { f: again + 10, x: eye[0], y: 285, zoom: 2.5, turn: 0.05, blur: 18, ease: cut },
      { f: breath, zoom: 2.75, ease: "linear" },
      { f: breath, x: 390, y: 330, zoom: 1.08, turn: 0, blur: 7, ease: cut },
      { f: len, x: 440, y: 296, zoom: 1.5, ease: "in" }, // pushing in as it fills its chest
    ],
    cast: [
      { ...sky, keys: [{ f: 0, ...sunAt }] },
      ...tufts,
      { ...cat, keys: [
        { f: 0, ...catAt, parts: { head: { turn: 0.1 } } },
        { f: asked - 6, parts: { head: { turn: 0.16 } } }, { f: again, parts: { head: { turn: 0.26 } }, ease: "back" },
      ] },
      { ...woof, keys: [
        { f: 0, ...woofAt, x: 960 }, { f: 12, x: 960 }, { f: there, x: woofAt.x, ease: "out" },
        { f: again + 12, sy: 1 }, { f: again + 15, sy: 0.93, sx: 1.05 }, { f: again + 22, sy: 1, sx: 1 },
        { f: puzzled + 4, look: [520, -300] }, // it looks up to think
        { f: breath, sy: 1, sx: 1, look: false, set: {} }, { f: len - 2, sy: 0.9, sx: 1.1, set: { eyes: "wide" }, parts: { head: { turn: -0.08 } } },
      ] },
    ],
  };
});

// The answer is a bark, and the bark is a line.
shot("bark", ({ speak, fx }) => {
  fx.air(0, 0.55, 0.6, 0, 700, "in");
  fx.knock(16, 110, 1.6);
  speak(16, "bark", { x: 60, size: 46, linger: 16, duck: 0.2, poses: null }); // The bark keeps its own big mouth.
  fx.whistle(20, 392, 1568, 1.9, 0.34);
  fx.chirp(26, 1900, 2800, 2, 0.16, 0.3); fx.chirp(40, 2400, 3200, 2, 0.14, -0.3);
  return {
    len: 74,
    back: [{ kind: "burst", color: "red", flash: "#ff7183", at: [320, 330], spin: 0.02, depth: 0.5 }],
    front: [{ kind: "speed", angle: -PI / 2, color: "milk", alpha: 0.55, count: 26, speed: 60, from: 17 }],
    shake: [16, 46, 10],
    flash: { from: 16, to: 24, color: "milk" },
    camera: [
      { f: 0, x: 320, y: 330, zoom: 1.12 }, { f: 15, zoom: 0.88, ease: "out" }, // leaning back with the breath
      { f: 19, zoom: 1.34, turn: 0.07, ease: "back" }, { f: 44, zoom: 1.2, turn: -0.05 },
      { f: 74, y: -260, zoom: 1, turn: 0, ease: "in" }, // and up after the line as it leaves
    ],
    cast: [
      { id: "woof", use: "woofhead", keys: [
        { f: 0, x: 320, y: 640, scale: 2.2, sy: 0.9, sx: 1.08, set: { eyes: "wide", neck: "long" } },
        { f: 12, sy: 1.1, sx: 0.94 }, { f: 15, sy: 1.14, sx: 0.92 },
        { f: 18, sy: 0.9, sx: 1.12, set: { eyes: "wide", mouth: "woof", neck: "long" }, ease: "out" }, { f: 26, sy: 1, sx: 1, ease: "back" },
      ] },
      { use: "barkline", z: 2, keys: [{ f: 0, x: 322, y: 548, scale: 1.6, draw: 0 }, { f: 17, draw: 0 }, { f: 54, draw: 1, ease: "out" }] },
    ],
  };
});

shot("flight", ({ fx }) => {
  fx.whistle(0, 1568, 880, 0.8, 0.3, -0.4); fx.whistle(16, 880, 1760, 0.7, 0.28, 0.4);
  fx.air(0, 1.4, 0.45, 0, 1800); fx.chirp(8, 2600, 3300, 2, 0.1, 0.5);
  const trail = i => ({ use: "spark", z: 1, keys: [{ f: 0, x: 40 - i * 70, y: 300, scale: 1.3 - i * 0.25 }],
    sway: [{ prop: "y", amp: 44 - i * 6, per: 15, phase: -0.16 * (i + 1) }, { prop: "turn", amp: 1.2, per: 9, phase: i / 3 }] });
  return {
    len: 34, drift: 6, aperture: 9,
    back: [
      { kind: "sky", colors: ["blue", "sky", "milk"], soft: true, from: -200, y: 470 },
      { kind: "clouds", y: 170, spread: 260, count: 6, speed: 13, depth: 0.2 },
      { kind: "mountains", y: 480, amp: 200, step: 300, color: "lilac", depth: 0.3, seed: 5 },
      { kind: "hills", y: 500, amp: 40, wave: 430, color: "teal", speed: 17, depth: 0.45, seed: 3 },
      { kind: "hills", y: 550, amp: 22, wave: 560, color: "leaf", speed: 38, depth: 0.72, seed: 8 },
      { kind: "ground", y: 596, color: "mint" },
    ],
    front: [{ kind: "speed", tints: ["milk", "gold"], alpha: 0.7, count: 22, speed: -70 }],
    camera: [{ f: 0, x: 320, y: 300, zoom: 1.4, turn: -0.1 }, { f: 17, zoom: 1, turn: 0.07 }, { f: 34, x: 470, y: 380, zoom: 1.7, turn: 0.2, ease: "in" }],
    cast: [
      { use: "barkline", z: 2, keys: [{ f: 0, x: 60, y: 300, turn: PI / 2, scale: 1 }],
        sway: [{ prop: "y", amp: 40, per: 15 }, { prop: "sx", amp: 0.3, per: 8 }, { prop: "turn", amp: 0.1, per: 15, phase: 0.25 }] },
      trail(0), trail(1), trail(2),
    ],
  };
});

// It comes down between them and draws one daisy. One bark, one daisy.
shot("one", ({ speak, fx }) => {
  const start = 12, span = 66, times = schedule(symbols.barkmark.parts), total = times[times.length - 1].to;
  const scale = [523, 587, 659, 784, 880, 1047, 1175, 1319];
  fx.whistle(0, 1760, 440, 0.5, 0.26); fx.knock(start, 200, 0.8);
  times.forEach(({ from, to }, i) => {
    const f = start + round(span * from / total), seconds = (to - from) / total * span / fps;
    if (i === 0) fx.whistle(f, 330, 660, seconds, 0.3);
    else if (i === 1) fx.whistle(f, 660, 700, seconds, 0.2);
    else if (i === 2) fx.whistle(f, 587, 494, seconds, 0.26, -0.2);
    else if (i < 11) fx.whistle(f, scale[i - 3], scale[i - 3] * 1.03, seconds, 0.3, (i - 6.5) / 6);
    else if (i === 11) fx.whistle(f, 880, 880, seconds, 0.3);
    else fx.whistle(f, 660, 1320, seconds, 0.3);
  });
  const born = start + span + 4, bloom = [320, 390];
  fx.pop(born);
  const said = speak(born + 10, "child", { linger: 6 });
  const wide = said + 8;
  const counted = speak(wide + 6, "one");
  const agreed = speak(counted + 6, "woof1", { linger: 6 });
  fx.knock(counted + 6, 150, 1, 0.3);
  const want = agreed + 10, wanted = speak(want, "more", { linger: 8 }), len = wanted + 12;
  fx.chirp(want, 900, 1800, 2, 0.14, -0.3);
  return {
    len, back: land, drift: 2,
    camera: [
      { f: 0, x: 320, y: 10, zoom: 1.2, turn: 0.2, focus: 0.2, blur: 10 }, // still in the sky it fell out of
      { f: start, x: 320, y: 486, zoom: 1.8, turn: 0, focus: 1, blur: 12 }, // where it lands
      { f: start + span, x: 320, y: 420, zoom: 1.32, blur: 9 }, // rising with the stem
      { f: born }, { f: born + 8, x: bloom[0], y: bloom[1] + 6, zoom: 2.2, blur: 16, ease: "back" },
      { f: wide, zoom: 2.35, ease: "linear" },
      { f: wide, x: 320, y: 342, zoom: 1.03, blur: 7, ease: cut }, // the three of them
      { f: want, zoom: 1.1, ease: "linear" },
      { f: want, x: 150, y: 388, zoom: 2.3, turn: -0.08, blur: 16, ease: cut }, // and the cat wants more
      { f: len, zoom: 2.6, ease: "linear" },
    ],
    cast: [
      { ...sky, keys: [{ f: 0, ...sunAt }] },
      ...tufts,
      { ...cat, look: "daisy", stretch: 0.25, keys: [
        { f: 0, ...catAt, parts: { head: { turn: 0.16 } } },
        { f: wide + 4, parts: { head: { turn: 0.16 } } }, { f: wide + 10, parts: { head: { turn: 0.3 } }, look: "woof", ease: "back" },
        { f: want - 2 }, { f: want + 9, hop: 54, parts: { head: { turn: 0.05 } } }, { f: want + 18, hop: 30 },
      ] },
      { ...woof, look: "daisy", keys: [
        { f: 0, ...woofAt }, { f: counted + 6, sy: 1, look: "cat" }, { f: counted + 9, sy: 0.92, sx: 1.06 }, { f: counted + 16, sy: 1, sx: 1 },
      ] },
      { use: "spark", z: 3, smear: 3, to: start + 2, keys: [{ f: 0, x: 420, y: -420, scale: 1.6 }, { f: start, x: 320, y: 556, turn: 3, ease: "in" }] },
      { use: "barkmark", z: 1, to: born + 6, keys: [
        { f: 0, ...first, draw: 0 }, { f: start, draw: 0 }, { f: start + span, draw: 1, ease: "linear" },
        { f: born, alpha: 1 }, { f: born + 5, alpha: 0 },
      ] },
      { id: "daisy", use: "daisy", z: 1, from: born, shadow: { size: 30 }, blink: [47, 6], look: "cat", keys: [
        { f: born, ...first, scale: 0.7 }, { f: born + 8, scale: 1, ease: "spring" },
        { f: said, parts: { petals: { turn: 0.4 } } },
      ], sway: [{ part: "bloom", prop: "turn", amp: 0.05, per: 34 }] },
    ],
  };
});

// More. Every bark is a daisy, until one bark too many makes the first one grow up.
shot("more", ({ speak, fx }) => {
  const beats = [6, 26, 42, 54, 64], mouth = [459, 342];
  beats.forEach((f, i) => {
    speak(f, "bark" + (i + 2), { bubble: i === 0, linger: 4, duck: 0.2, poses: null, size: 34 });
    fx.knock(f, 150 + i * 18, 1, 0.3);
    fx.pop(f + 6, (spots[i][0] - 320) / 500);
    speak(f + 9, "child" + (i + 2), { bubble: false, duck: 0.1, gain: 0.6, pan: (spots[i][0] - 320) / 500 });
  });
  speak(31, "more2", { linger: 4, duck: 0.2 });
  const gulp = 84, big = 106;
  fx.air(gulp, 0.9, 0.6, 0.3, 700, "in"); fx.slide(gulp, 90, 260, 0.9, 0.14, 0.3);
  const roared = speak(big, "barkbig", { at: "bottom", size: 54, linger: 0, duck: 0.15, poses: null });
  fx.knock(big, 70, 2.2); fx.slide(big + 2, 60, 30, 1.6, 0.3, 0, "sawtooth"); fx.whistle(big + 4, 220, 1760, 1.2, 0.3);
  const grown = big + 30, low = Math.max(roared, grown) + 8;
  fx.slide(low - 4, 300, 70, 0.6, 0.16, 0, "sawtooth");
  const said = speak(low, "notakid", { at: "bottom", linger: 8, fill: "pale" }), len = said + 10;
  const whips = beats.map((f, i) => ({ f: f + 4, x: 320 + (spots[i][0] - 320) * 0.5, y: 440, zoom: 1.3 + 0.07 * i, turn: (i % 2 ? 1 : -1) * 0.05, ease: "out" }));
  return {
    len, back: land, front: lawn, drift: 2,
    shake: [[big, big + 34, 12]],
    ambient: [{ f: 0, color: "#ffffff" }, { f: big + 14, color: "#ffffff" }, { f: grown + 6, color: night }],
    lights: [{ on: "sun", radius: 210, color: "#fff3c4", glow: 0.3, from: big + 14 }],
    camera: [
      { f: 0, x: 320, y: 342, zoom: 1.1, blur: 7 }, ...whips,
      { f: gulp - 4, x: 330, y: 350, zoom: 1.06, turn: 0 },
      { f: gulp, x: eye[0], y: 300, zoom: 2.1, blur: 16, ease: cut }, { f: big, zoom: 2.6, ease: "in" }, // the big breath
      { f: big, x: 320, y: 330, zoom: 0.98, blur: 5, ease: cut },
      { f: grown + 2, x: 392, y: 150, zoom: 0.8, turn: -0.03, ease: "out" }, // back and up to get all of it in
      { f: low },
      { f: low, x: face[0], y: face[1], zoom: 1.3, turn: 0.06, blur: 14, ease: cut }, // its new face
      { f: len, zoom: 1.6, ease: "linear" },
    ],
    cast: [
      { ...sky, keys: [{ f: 0, ...sunAt }, { f: grown, set: { eyes: "wide" } }] },
      ...tufts,
      { ...cat, look: "woof", stretch: 0.25, keys: [
        { f: 0, ...catAt, parts: { head: { turn: 0.2 } } },
        { f: 30 }, { f: 37, hop: 50 }, { f: 44, hop: 34 }, { f: 52, hop: 44 }, { f: 60, hop: 30 }, { f: 68, hop: 40 },
        { f: big + 4, look: "daisy", set: { eyes: "wide" } }, { f: grown, parts: { head: { turn: 0.5 } } },
      ] },
      { ...woof, look: false, keys: [
        { f: 0, ...woofAt },
        ...beats.flatMap(f => [{ f: f - 3, sy: 1.08, sx: 0.95 }, { f, sy: 0.9, sx: 1.1, set: { mouth: "woof" } }, { f: f + 7, sy: 1, sx: 1, set: { mouth: "rest" } }]),
        { f: gulp }, { f: big - 3, sy: 1.22, sx: 1.16, set: { eyes: "wide" }, ease: "out" },
        { f: big, sy: 0.84, sx: 1.2, set: { eyes: "wide", mouth: "woof" } }, { f: big + 26, sy: 1, sx: 1, set: { eyes: "wide", mouth: "rest" }, look: "daisy", ease: "back" },
      ] },
      ...beats.map((f, i) => ({ use: "spark", z: 6, smear: 3, smearAt: 6, from: f, to: f + 7,
        keys: [{ f, x: mouth[0], y: mouth[1], scale: 0.8 }, { f: f + 6, x: spots[i][0], y: spots[i][1] - 90, turn: 4, hop: 80, ease: "linear" }] })),
      { id: "daisy", use: "daisy", z: 1, shadow: { size: 30 }, blink: [47, 6], look: "cat", keys: [
        { f: 0, ...first, parts: { bloom: { x: 0, y: 0 }, petals: { turn: 0.4 } } }, { f: big + 4 },
        { f: grown, ...giant, set: { eyes: "sad" }, ease: "spring" },
      ], sway: [{ part: "bloom", prop: "turn", amp: 0.04, per: 44 }] },
      ...garden().map((d, i) => ({ ...d, from: beats[i] + 6, look: "daisy", keys: [
        { f: beats[i] + 6, ...d.keys[0], scale: d.keys[0].scale * 0.3 }, { f: beats[i] + 16, scale: d.keys[0].scale, ease: "spring" },
        { f: grown, set: { eyes: "wide" } },
      ] })),
    ],
  };
});

// It is dark under the daisy. The sun gets a word out round the side of it.
shot("problem", ({ speak, fx }) => {
  fx.slide(4, 400, 900, 0.4, 0.1, 0.4); fx.bubble(14, 5, 0.4);
  const problem = speak(22, "problem");
  const apply = speak(problem + 6, "ants", { linger: 10 });
  const down = apply + 12, told = speak(down + 6, "barkants", { linger: 6 }), len = told + 10;
  return {
    len, back: land, front: lawn, drift: 2, ambient: night,
    lights: [{ on: "sun", color: "#fff3c4", glow: 0.35, keys: [{ f: 0, scale: 0.95 }, { f: 6 }, { f: 18, scale: 1.6, ease: "back" }] },
      { at: [320, 440], radius: 330, color: "#cfd4ff", power: 0.6 }],
    camera: [
      { f: 0, x: face[0], y: face[1], zoom: 1.6, turn: 0.06, blur: 14 }, { f: 6 },
      { f: 18, x: 590, y: 90, zoom: 1.2, turn: 0, blur: 8 }, // over to where the sun is squeezing out
      { f: down, zoom: 1.3, ease: "linear" },
      { f: down, x: 300, y: 410, zoom: 1.55, blur: 9, ease: cut }, // and down to the two in the dark
      { f: len, zoom: 1.7, ease: "linear" },
    ],
    cast: [
      { ...sky, keys: [{ f: 0, ...sunAt, set: { eyes: "wide" } }, { f: 6 }, { f: 18, x: 722, y: 66, scale: 1.1, set: {}, ease: "back" }] },
      ...tufts,
      { ...cat, look: "woof", keys: [{ f: 0, ...catAt, set: { eyes: "wide" }, parts: { head: { turn: 0.3 } } }, { f: down, set: {} }, { f: down + 8, hop: 26 }] },
      { ...woof, look: "cat", keys: [{ f: 0, ...woofAt, set: { eyes: "wide" } }, { f: down, set: {} }] },
      { id: "daisy", use: "daisy", z: 1, shadow: { size: 30 }, look: "sun", keys: [{ f: 0, ...giant, set: { eyes: "sad" } }], sway: [{ part: "bloom", prop: "turn", amp: 0.04, per: 44 }] },
      ...garden({ set: { eyes: "wide" } }).map(d => ({ ...d, look: "sun" })),
    ],
  };
});

// So it barks ants. They are drawn, they are real, and they take the problem away.
shot("ants", ({ speak, fx }) => {
  const count = 5, born = 18, march = 44, lift = 92, away = lift + 14, len = away + 68, mouth = [459, 342];
  speak(6, "barksmall", { linger: 4, duck: 0.2, poses: null, size: 34 });
  fx.knock(6, 240, 1, 0.3);
  for (let i = 0; i < count; i++) fx.pop(born + i * 4, 0.5);
  for (let f = march; f < len - 6; f += 5) fx.chirp(f, 3100 + (f % 3) * 240, 3600, 1, 0.07, 0.5 - (f - march) / 120);
  fx.knock(lift, 240, 1.3); fx.slide(lift, 200, 760, 0.5, 0.13);
  const sung = speak(away + 14, "bye", { at: "bottom", linger: 6, fill: "pale" });
  fx.whistle(away + 50, 1175, 1568, 0.7, 0.22, 0.2);
  const ants = Array.from({ length: count }, (_, i) => {
    const under = 240 + i * 40, row = i % 2 ? 8 : 0, pop = born + i * 4, x = 690 + i * 58;
    return { id: i === 2 ? "lead" : undefined, use: "ant", z: 3, from: pop, shadow: { size: 13 }, stride: { parts: ["al1", "al2"], length: 24, amp: 0.55 }, keys: [
      { f: pop, x, y: 578 + row, scale: -0.4, sy: -1 }, { f: pop + 8, scale: -1.7, ease: "spring" },
      { f: march, x }, { f: lift - 4 + (i % 3), x: under, ease: "inout" },
      { f: lift + 6, x: under, y: 566 + row }, { f: away, x: under, y: 566 + row },
      { f: away + 2, scale: 1.7, sy: 1 }, { f: len, x: under + 1500, ease: "in" },
    ] };
  });
  return {
    len, back: land, drift: 2,
    ambient: [{ f: 0, color: night }, { f: away + 14, color: night }, { f: away + 46, color: "#ffffff" }],
    // What a bark draws glows for a while, so the ants bring their own light.
    lights: [{ on: "sun", radius: 340, color: "#fff3c4", glow: 0.3, to: away + 46 }, { at: [320, 440], radius: 330, color: "#cfd4ff", power: 0.6, to: away + 46 },
      { on: "lead", radius: 250, color: "#fff6c9", glow: 0.22, from: born, to: away + 46, flicker: 0.06 }],
    camera: [
      { f: 0, x: 300, y: 410, zoom: 1.7, blur: 9 }, { f: 4, x: 470, y: 344, zoom: 1.9, ease: "out" }, { f: 9 },
      { f: born + 4, x: 770, y: 506, zoom: 1.85, blur: 12 }, // along the line to where they are drawn
      { f: march },
      { f: lift - 4, x: 330, y: 506, zoom: 1.65, ease: "inout" }, // travelling with them
      { f: lift }, { f: lift + 10, x: 400, y: 250, zoom: 0.8, turn: -0.03, blur: 5, ease: "back" }, // the lift
      { f: away }, { f: len, x: 640, y: 250, zoom: 0.8, turn: 0.02, ease: "in" }, // and after them a little way
    ],
    cast: [
      { ...sky, keys: [{ f: 0, x: 722, y: 66, scale: 1.1 }, { f: away + 20 }, { f: away + 50, ...sunAt, set: { eyes: "happy" } }] },
      ...tufts,
      { ...cat, look: "woof", keys: [{ f: 0, ...catAt, parts: { head: { turn: 0.3 } } }, { f: born, look: [700, 560] }, { f: lift, look: "daisy" }] },
      { ...woof, look: false, keys: [
        { f: 0, ...woofAt }, { f: 3, sy: 1.08, sx: 0.95 }, { f: 6, sy: 0.9, sx: 1.1, set: { mouth: "woof" } }, { f: 14, sy: 1, sx: 1, set: { mouth: "rest" } },
        { f: born, look: [700, 560] }, { f: lift, look: "daisy" },
      ] },
      { use: "spark", z: 6, smear: 3, smearAt: 6, from: 6, to: born + 2,
        keys: [{ f: 6, x: mouth[0], y: mouth[1], scale: 0.9 }, { f: born, x: 700, y: 560, turn: 5, hop: 110, ease: "linear" }] },
      { id: "daisy", use: "daisy", z: 1, shadow: { size: 30 }, look: "cat", keys: [
        { f: 0, ...giant, set: { eyes: "sad" } }, { f: lift },
        { f: lift + 6, y: 536, turn: 0.03, set: { eyes: "wide" }, ease: "out" }, { f: away },
        { f: len, x: giant.x + 1500, turn: 0.1, ease: "in" },
      ], sway: [{ prop: "y", amp: 3, per: 6, from: lift + 6, on: 2 }] },
      ...garden({ set: { eyes: "wide" } }).map(d => ({ ...d, look: "daisy", keys: [...d.keys, { f: away + 40, set: { eyes: "happy" } }] })),
      ...ants,
    ],
  };
});

// Evening. The cat nearly asks again.
shot("again", ({ speak, fx }) => {
  fx.chirp(2, 2500, 2100, 2, 0.06, -0.4); fx.chirp(9, 2300, 2700, 1, 0.05, 0.4);
  const asked = speak(16, "askagain", { linger: 2 });
  fx.air(asked - 10, 0.7, 0.5, 0.3, 900, "in"); fx.slide(asked - 2, 700, 180, 0.2, 0.1, -0.3);
  const woofed = speak(asked + 18, "woof3", { at: "bottom", linger: 4 });
  fx.knock(asked + 18, 150, 1, 0.3);
  const pop = woofed + 3, head = [140, 314];
  fx.pop(pop, -0.3);
  const said = speak(pop + 12, "tiny", { linger: 10 }), close = said + 8, len = close + 32;
  fx.slide(close, 520, 90, 0.9, 0.14);
  return {
    len, back: dusk, drift: 2,
    ambient: "#d8a8d8",
    lights: [{ at: [150, 424], depth: 0.3, radius: 330, color: "#fff0b8", glow: 0.3 },
      { on: "tiny", offset: [0, -170], radius: 120, color: "#ffffff", glow: 0.25, from: pop, keys: [{ f: pop, scale: 0.3 }, { f: pop + 10, scale: 1, ease: "back" }] }],
    iris: { from: close, to: close + 24, at: [head[0], head[1] - 71] },
    camera: [
      { f: 0, x: 320, y: 342, zoom: 1.05, blur: 7 }, { f: asked - 10, x: 300, y: 352, zoom: 1.2, ease: "linear" },
      { f: asked - 10, x: eye[0], y: 285, zoom: 2.4, blur: 18, ease: cut }, // the eye has heard the question
      { f: woofed, zoom: 3, ease: "linear" },
      { f: woofed, x: 150, y: 300, zoom: 2.1, turn: -0.04, blur: 16, ease: cut }, // and the cat gets its answer
      { f: len, zoom: 2.35, ease: "linear" },
    ],
    cast: [
      ...tufts,
      { ...cat, look: "woof", keys: [
        { f: 0, ...catAt, parts: { head: { turn: 0.2 } } },
        { f: asked - 2 }, { f: asked + 2, set: { eyes: "wide" }, parts: { head: { turn: 0 } }, look: false, ease: "back" },
        { f: pop, sy: 1 }, { f: pop + 3, sy: 0.9, sx: 1.06 }, { f: pop + 10, sy: 1, sx: 1, look: [140, 0], ease: "back" },
      ] },
      { ...woof, look: "cat", keys: [
        { f: 0, ...woofAt }, { f: asked - 12 }, { f: asked, sy: 1.12, sx: 1.08, set: { eyes: "wide" }, ease: "out" },
        { f: asked + 18, sy: 1.12, sx: 1.08 }, { f: asked + 21, sy: 0.92, sx: 1.06 }, { f: asked + 28, sy: 1, sx: 1, set: {} },
      ] },
      ...garden({ set: { eyes: "blink" } }).map(d => ({ ...d, blink: null, keys: [...d.keys, { f: asked, set: { eyes: "wide" } }] })),
      { id: "tiny", use: "daisy", z: 6, from: pop, look: "cat", keys: [
        { f: pop, x: head[0], y: head[1], scale: 0.12 }, { f: pop + 12, scale: 0.42, ease: "spring" },
      ], sway: [{ part: "bloom", prop: "turn", amp: 0.08, per: 26 }] },
    ],
  };
});

shot("end", ({ fx }) => {
  fx.bubble(8, 4, 0.1); fx.whistle(20, 392, 330, 0.5, 0.2);
  return {
    len: 46,
    back: [{ kind: "fill", color: "ink" }, { kind: "stars", tints: ["milk", "gold", "pink"], count: 12, depth: 0.5 }],
    camera: [{ f: 0, x: 320, y: 340, zoom: 0.9 }, { f: 46, zoom: 1.25, turn: 0.04, ease: "linear" }],
    cast: [
      { use: "bigeye", keys: [{ f: 0, x: 320, y: 300, scale: 1.5, set: { eyes: "blink" } }, { f: 8, set: { eyes: "rest" }, parts: { pupil: { x: 0, y: 0 } } },
        { f: 18, parts: { pupil: { x: -9, y: 2 } } }, { f: 26, parts: { pupil: { x: 9, y: 2 } } }, { f: 36, set: { eyes: "blink" } }] },
      { use: "stamp", keys: [{ f: 0, x: 320, y: 420, scale: 0.85 }] },
    ],
  };
});

export const toon = {
  format: "ac.toon", version: 1,
  manifest: {
    code, title: "AC Toons 02 · Woof Bark", author: "@jeffrey", poster: 46,
    description: "How much bark would a woof bark bark if a woof bark could bark woof? Tap to apply ants.",
  },
  stage: { fps, paper: palette.paper, ink: palette.ink },
  palette, symbols, shots, cues, lines, takes,
  tap: { use: "ant", len: 30, scale: 1.6 },
};
export default toon;

if (import.meta.url === new URL(process.argv[1], "file:").href) {
  const out = fileURLToPath(new URL("../out/", import.meta.url));
  mkdirSync(out, { recursive: true });
  writeFileSync(out + "woofbark.toon.json", JSON.stringify(toon));
  // The piece loads the drawing first and the recordings after, so they travel apart.
  const lib = fileURLToPath(new URL("../../system/public/aesthetic.computer/lib/toons/", import.meta.url));
  mkdirSync(lib, { recursive: true });
  const note = "// Built by toons/episodes/woofbark.mjs. Edit that file and run it again.\nexport default ";
  const silent = JSON.stringify({ ...toon, takes: undefined });
  writeFileSync(lib + "woofbark.mjs", note + silent + ";\n");
  writeFileSync(lib + "woofbark.voices.mjs", note + JSON.stringify(takes) + ";\n");
  const spoken = lines.filter(l => l.take).length;
  console.log("woofbark", now, "frames", (now / fps).toFixed(1) + " s", silent.length, "bytes", cues.length, "cues", lines.length, "lines,", spoken, "recorded");
}
