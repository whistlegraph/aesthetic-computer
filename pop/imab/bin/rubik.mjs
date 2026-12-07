// rubik.mjs — imab's percussion as a Rubik's cube for the ear.
//
// @jeffrey 2026-12-04: "work out the percussion so every bar is like a
// different rubik's cube puzzle for the ear … as opposed to just this super
// repetitive dance trick".
//
// The groove is a cube state: a grid of voices (rows) × 16 sixteenth steps
// (columns), each cell a velocity 0..1. Every 8-bar phrase starts from the
// HOME groove; each bar applies one or two twists to the bar before it, so
// the state scrambles further bar by bar while staying continuous. On the
// last bar of every phrase (bar % 8 === 7) the cube is solved: it snaps back
// to HOME. Early in the record HOME is four on the floor (the dance trick
// arrives as the resolution, not the wallpaper); over the record an ARC
// migrates the kit voice by voice to live rock drums, so by the finale HOME
// is a driving rock beat (kick on 1 & 3 with the pushed eighths, big snare,
// ride eighths, crash on the phrase downbeat, a tom fill on each solve).
//
// Center pieces (never twisted): a kick on beat 1 (beat 0.0) and the
// backbeat ("back": clap → rock snare) on 2 and 4 (beats 1 and 3) in every bar outside the break.
//
// Twist vocabulary (each is a move on the state, written as in describeBar):
//   R(row,+n)   rotate one row n sixteenths to the right (wraps round the bar)
//   S(a↔b)      swap two rows' rhythms (each voice keeps its own sound/level)
//   F(face@b)   turn a 4×4 face 90° clockwise: four rows × the four sixteenths
//               of beat b. Faces share rows the way cube faces share edges:
//                 U = hat · open · shaker · pedal
//                 F = kick · ghost · rim · tomLo
//                 E = brush · rim · tomHi · hat
//   M(half)     mirror a half-bar: every twistable row's steps 0–7 or 8–15
//               are played backwards
//   W(row,feel) move a row onto another grid: "swing" (sixteenths swung to
//               2/3 of the eighth) or "tri" (triplets: e, & and a → ⅓, ⅔)
//
// Everything is seeded by the bar number, so bakes are reproducible.
// Pure module: no side effects on import.

const STEPS = 16;

// ── voices ──────────────────────────────────────────────────────────────
// Each voice has a DANCE sound and a ROCK sound. Over the record the ARC
// (arc(bar), 0 → 1) migrates the kit voice by voice: when arc(bar) passes a
// voice's `at`, its home pattern turns to rock, and its samples cross over
// within ±XF of that point (hit by hit, seeded). `level` is folded into each
// hit's gain (samples assumed peak-normalized, as hitbaker's `loud()`);
// `fade` voices thin out as the rock kit arrives. `hold` is a suggested cut
// (seconds, short fade) for long one-shots. `dark` = low-pass ~3.8 kHz.
const RK = "pop/gundrum/assets/rockkit", BR = "pop/gundrum/assets/brushes", RL = "pop/imab/samples/real";
const rk = (...n) => n.map((x) => `${RK}/rock-${x}.wav`);
export const RUBIK_VOICES = {
  kick:   { bus: "kick",  level: 0.95, at: 0.62, dance: [`${RL}/kick.wav`], rock: rk("kick-v2-01", "kick-v2-02", "kick-v2-03"), hold: 0.4 },
  back:   { bus: "back",  level: 0.85, at: 0.30, dark: true, dance: [`${RL}/clap.wav`, `${RL}/snare.wav`], rock: rk("snare-v2-01", "snare-v2-02", "snare-v2-03", "snare-v2-04"), hold: 0.32, rockLevel: 1.1 },
  ghost:  { bus: "back",  level: 0.24, at: 0.45, dark: true, dance: rk("snare-ghost-01", "snare-ghost-02", "snare-ghost-03"), rock: rk("snare-ghost-01", "snare-ghost-02", "snare-ghost-03"), hold: 0.18 },
  rim:    { bus: "back",  level: 0.40, at: 0.55, dark: true, dance: rk("snare-sidestick-01", "snare-sidestick-02"), rock: rk("snare-rim-v2-01", "snare-rim-v2-02", "snare-rim-v2-03"), hold: 0.14, rockLevel: 0.7 },
  hat:    { bus: "hat",   level: 0.38, at: 0.50, dance: [`${RL}/hat-closed.wav`, ...rk("hat-closed-tip-01", "hat-closed-tip-02")], rock: rk("ride-bow-v2-01", "ride-bow-v2-02", "ride-bow-v1-01", "ride-bow-v1-02"), hold: 0.09, rockHold: 0.6, rockLevel: 1.05 },
  open:   { bus: "open",  level: 0.34, at: 0.56, dance: [`${RL}/hat-open.wav`], rock: rk("hat-open-01", "hat-open-02", "hat-half-v2-01"), hold: 0.25, rockHold: 0.35 },
  pedal:  { bus: "open",  level: 0.40, at: 0.40, dance: rk("hat-pedal-01", "hat-pedal-02"), rock: rk("hat-pedal-01", "hat-pedal-02"), hold: 0.12 },
  shaker: { bus: "shakl", level: 0.30, at: 0.35, fade: true, dance: [`${RL}/shaker.wav`], rock: [`${RL}/shaker.wav`], hold: 0.14, note: "hitbaker splits the shaker over shakl/shakr: alternate by step" },
  tomHi:  { bus: "back",  level: 0.42, at: 0.50, dark: true, dance: rk("tom-high-v1-01", "tom-high-v1-02"), rock: rk("tom-high-v1-01-room", "tom-high-v1-02-room"), hold: 0.45 },
  tomLo:  { bus: "back",  level: 0.46, at: 0.50, dark: true, dance: rk("tom-floor-v1-01", "tom-floor-v1-02"), rock: rk("tom-floor-v2-01-room", "tom-floor-v2-02-room"), hold: 0.6 },
  brush:  { bus: "brush", level: 0.36, at: 0.40, fade: true, dance: [1, 2, 3, 4].map((i) => `${BR}/brush-snare-tap-0${i}.wav`), rock: [1, 2, 3, 4].map((i) => `${BR}/brush-snare-tap-0${i}.wav`), hold: 0.2 },
  crash:  { bus: "crash", level: 0.50, at: 0.45, dance: rk("crash-01-room", "crash-02-room"), rock: rk("crash-01-room", "crash-02-room", "crash-b-01-room"), hold: 2.2, note: "not a cube row: phrase downbeats once the arc passes 0.45" },
};
const XF = 0.08;
const ROWS = Object.keys(RUBIK_VOICES).filter((r) => r !== "crash");
const TWISTABLE = ROWS.filter((r) => r !== "back");     // the backbeat row is a center
const FACES = {
  U: ["hat", "open", "shaker", "pedal"],
  F: ["kick", "ghost", "rim", "tomLo"],
  E: ["brush", "rim", "tomHi", "hat"],
};
// rows that may trade rhythms: like for like, so a shaker run never lands on the kick
const SWAP_GROUPS = [["hat", "open", "pedal", "shaker", "brush"], ["kick", "ghost", "rim", "tomHi", "tomLo"]];
const CAP = { kick: 5, ghost: 6, tomHi: 3, tomLo: 3, open: 4, pedal: 4, rim: 5 };

// ── the ARC: dance (0) → kicking rock (1). Flat to bar 16, all rock by the
// finale door at 76; smoothstep between. The release edit cuts 40–48 and
// 64–72, so nothing essential is placed there: the kit is mostly dance
// through bar 40, mid-migration 48–64, rock from 72 ────────────────────
export const arc = (bar) => {
  const t = Math.min(Math.max((bar - 16) / 60, 0), 1);
  return t * t * (3 - 2 * t);
};

// ── the solved cubes: DANCE home and ROCK home ─────────────────────────
const row = (cells) => { const r = new Array(STEPS).fill(0); for (const [s, v] of cells) r[s] = v; return r; };
const DANCE = {
  kick:   row([[0, 1], [4, 0.86], [8, 0.92], [12, 0.86]]),
  back:   row([[4, 1], [12, 1]]),
  ghost:  row([[7, 0.7], [10, 0.55], [15, 0.8]]),
  rim:    row([[3, 0.55], [11, 0.5]]),
  hat:    row([[2, 1], [6, 1], [10, 1], [14, 1], [5, 0.4], [13, 0.4]]),
  open:   row([[6, 0.9], [14, 0.9]]),
  pedal:  row([[4, 0.6], [12, 0.6]]),
  shaker: row([[1, 0.6], [3, 0.8], [5, 0.6], [7, 0.8], [9, 0.6], [11, 0.8], [13, 0.6], [15, 0.8]]),
  tomHi:  row([]),
  tomLo:  row([[14, 0.55]]),
  brush:  row([[2, 0.6], [9, 0.5]]),
};
// a driving rock beat: kick on 1 and 3 with the pushed eighths (the & of 2
// and of 3), big snare on 2 & 4, ride eighths, ghosts leaning into the snare
const ROCK = {
  kick:   row([[0, 1], [6, 0.8], [8, 0.95], [10, 0.78]]),
  back:   row([[4, 1], [12, 1]]),
  ghost:  row([[3, 0.6], [11, 0.55], [15, 0.7]]),
  rim:    row([]),
  hat:    row([[0, 1], [2, 0.7], [4, 0.95], [6, 0.7], [8, 1], [10, 0.7], [12, 0.95], [14, 0.7]]),
  open:   row([[14, 0.8]]),
  pedal:  row([[4, 0.5], [12, 0.5]]),
  shaker: row([[2, 0.5], [6, 0.5], [10, 0.5], [14, 0.5]]),
  tomHi:  row([]),
  tomLo:  row([]),
  brush:  row([]),
};
const homeFor = (a) => ({ grid: Object.fromEntries(ROWS.map((r) => [r, (a >= RUBIK_VOICES[r].at ? ROCK : DANCE)[r].slice()])), feel: {} });
// the solve bar: home, and once the toms have gone rock, a fill round them on beat 4
const solveFor = (a) => {
  const st = homeFor(a);
  if (a >= RUBIK_VOICES.tomLo.at) {
    st.grid.tomHi = row([[13, 0.75], [14, 0.8]]);
    st.grid.tomLo = row([[15, 0.95]]);
    st.grid.ghost = st.grid.ghost.map((v, s) => (s >= 12 ? 0 : v));
    st.grid.hat = st.grid.hat.map((v, s) => (s > 12 ? 0 : v));
  }
  return st;
};
const clone = (st) => ({ grid: Object.fromEntries(ROWS.map((r) => [r, st.grid[r].slice()])), feel: { ...st.feel } });

// ── arrangement facts (imab --reveal) ──────────────────────────────────
const SUNG = [[8, 16], [24, 40], [56, 64], [76, 92]];
export const sung = (bar) => SUNG.some(([a, b]) => bar >= a && bar < b);
export const inBreak = (bar) => bar >= 72 && bar < 76;
const silent = (bar) => bar < 8 || bar >= 96;
const solved = (bar) => bar % 8 === 7;

// ── determinism ────────────────────────────────────────────────────────
const hash = (...k) => {
  let h = 2166136261;
  for (const x of k) { h ^= Math.floor(x * 977) & 0xffff; h = Math.imul(h, 16777619) >>> 0; h ^= h >>> 13; }
  return (Math.imul(h, 0x5bd1e995) >>> 0) / 4294967296;
};
const choose = (arr, ...k) => arr[Math.floor(hash(...k) * arr.length)];

// ── the moves ──────────────────────────────────────────────────────────
const MOVES = {
  R(st, bar, k) {
    const live = TWISTABLE.filter((r) => st.grid[r].some((v) => v));
    const r = choose(live, bar, k, 1);
    const n = choose([1, 2, 3, 5, 6, 7, 10, 13, 14, 15], bar, k, 2);
    const src = st.grid[r];
    st.grid[r] = src.map((_, s) => src[(s - n + STEPS) % STEPS]);
    return `R(${r},+${n})`;
  },
  S(st, bar, k) {
    const g = choose(SWAP_GROUPS, bar, k, 3);
    const a = choose(g, bar, k, 4), b = choose(g.filter((x) => x !== a), bar, k, 5);
    [st.grid[a], st.grid[b]] = [st.grid[b], st.grid[a]];
    return `S(${a}↔${b})`;
  },
  F(st, bar, k) {
    const name = choose(Object.keys(FACES), bar, k, 6), rows = FACES[name];
    const beat = choose([0, 1, 2, 3], bar, k, 7), c0 = beat * 4;
    const old = rows.map((r) => st.grid[r].slice(c0, c0 + 4));
    rows.forEach((r, i) => { for (let c = 0; c < 4; c++) st.grid[r][c0 + c] = old[3 - c][i]; });
    return `F(${name}@${beat + 1})`;
  },
  M(st, bar, k) {
    const half = hash(bar, k, 8) < 0.5 ? 0 : 1, a = half * 8;
    for (const r of TWISTABLE) {
      const seg = st.grid[r].slice(a, a + 8).reverse();
      for (let i = 0; i < 8; i++) st.grid[r][a + i] = seg[i];
    }
    return `M(${half ? "back" : "front"})`;
  },
  W(st, bar, k) {
    const r = choose(["ghost", "hat", "shaker", "brush", "rim", "pedal", "tomHi"], bar, k, 9);
    const feel = (st.feel[r] ?? "straight") === "straight" ? choose(["swing", "tri"], bar, k, 10) : "straight";
    st.feel[r] = feel;
    return `W(${r},${feel})`;
  },
};
const MOVE_WEIGHTS = [["R", 0.32], ["S", 0.18], ["F", 0.24], ["M", 0.1], ["W", 0.16]];
const pickMove = (bar, k) => {
  let x = hash(bar, k, 0);
  for (const [m, w] of MOVE_WEIGHTS) { if ((x -= w) < 0) return m; }
  return "R";
};

// ── centers, caps ──────────────────────────────────────────────────────
// Early sung bars keep the dance kick pinned (four on the floor under his
// first verses); everywhere else the kick twists with the rest.
const kickPinned = (bar) => arc(bar) < 0.12 && sung(bar);
const enforce = (st, bar, home) => {
  st.grid.back = home.grid.back.slice();
  if (kickPinned(bar)) st.grid.kick = home.grid.kick.slice();
  st.grid.kick[0] = 1;
  // never fewer than three kicks: a swap that empties the row takes home's back
  for (const [s, v] of home.grid.kick.map((v, s) => [s, v]).filter(([, v]) => v)) {
    if (st.grid.kick.filter((x) => x).length >= 3) break;
    if (!st.grid.kick[s] && !st.grid.kick[s - 1] && !st.grid.kick[s + 1]) st.grid.kick[s] = v;
  }
  // THE KICK'S GRAMMAR (@jeffrey 2026-12-06: "some of the kicks around 0:39 feel too
  // polyrhythmic, arhythmic … work on the intellectual aspect of the percussion … make sure
  // it vibes"). A twist could leave the whole row one sixteenth late (bars 17-18: kicks on
  // the "e" of 2, 3 and 4, each a flam against the beat it just missed). So the puzzle is
  // still free, but the kick only stands where a drummer's foot goes:
  //   · on a beat, an "&" or an "a" (the pickup into the next beat)
  //   · on an "e" only as the second of a double (a kick on the beat before it), and never
  //     straight after the backbeat — otherwise it moves on to the "&", or goes
  //   · never three sixteenths running
  //   · the bar's second half always has its foot down: beat 3, its push or its "&"
  if (!kickPinned(bar)) {
    const k = st.grid.kick;
    for (const s of [1, 5, 9, 13]) {
      if (!k[s] || (k[s - 1] && s !== 5 && s !== 13)) continue;
      if (!k[s + 1]) k[s + 1] = k[s];
      k[s] = 0;
    }
    for (let s = 1; s < STEPS - 1; s++) if (k[s - 1] && k[s] && k[s + 1]) k[s] = 0;
    if (!k[7] && !k[8] && !k[10]) k[8] = home.grid.kick[8] || home.grid.kick[0] || 1;
  }
  for (const [r, cap] of Object.entries(CAP)) {
    const cells = st.grid[r].map((v, s) => [v, s]).filter(([v]) => v);
    if (cells.length <= cap) continue;
    // keep the loudest, then those nearest a beat; the center always stays
    cells.sort((a, b) => (r === "kick" && b[1] === 0) - (r === "kick" && a[1] === 0) || b[0] - a[0] || (a[1] % 4) - (b[1] % 4));
    const keep = new Set(cells.slice(0, cap).map(([, s]) => s));
    st.grid[r] = st.grid[r].map((v, s) => (keep.has(s) ? v : 0));
  }
  return st;
};
const sig = (st) => ROWS.map((r) => st.grid[r].map((v) => (v ? 1 : 0)).join("") + (st.feel[r] ?? "")).join("|");

// ── the walk: replay the phrase from its home, so any bar can be asked alone ──
const cache = new Map();
const walk = (bar) => {
  if (cache.has(bar)) return cache.get(bar);
  const start = bar - (bar % 8);
  const home = homeFor(arc(start));
  let st = clone(home);
  const seen = new Set([sig(home)]);
  let out = { st, moves: ["home"] };
  for (let b = start; b <= bar; b++) {
    if (solved(b)) { out = { st: solveFor(arc(b)), moves: [arc(b) >= RUBIK_VOICES.tomLo.at ? "solve → rock home + tom fill" : "solve → home"] }; break; }
    const twists = sung(b) || inBreak(b) ? 1 : 2;
    let moves = [], next = st;
    for (let attempt = 0; attempt < 24; attempt++) {
      const trial = clone(st); moves = [];
      for (let t = 0; t < twists; t++) { const k = attempt * 8 + t; moves.push(MOVES[pickMove(b, k)](trial, b, k)); }
      enforce(trial, b, home);
      next = trial;
      if (!seen.has(sig(trial))) break;   // every bar a new puzzle
    }
    seen.add(sig(next));
    st = next;
    out = { st, moves };
  }
  cache.set(bar, out);
  return out;
};

const SUB = {
  straight: [0, 0.25, 0.5, 0.75],
  swing: [0, 1 / 3, 0.5, 5 / 6],
  tri: [0, 1 / 3, 2 / 3, 2 / 3],     // the "a" folds into the last triplet
};

// which kit a hit plays: dance below the voice's crossover, rock above, a
// seeded mix within ±XF of it
const kitFor = (voice, bar, salt) => {
  const a = arc(bar), at = RUBIK_VOICES[voice].at;
  if (a <= at - XF) return "dance";
  if (a >= at + XF) return "rock";
  return hash(bar, salt, 21) < (a - (at - XF)) / (2 * XF) ? "rock" : "dance";
};

// ── public ─────────────────────────────────────────────────────────────
// rubikBar(bar, { backbeat = true, kick = true }) →
//   [{ voice, beat, gain, kit, sample, bus, dark, hold }]
//   beat: [0, 4) within the bar; sample: repo-relative path; hold: seconds
//   backbeat:false drops the 2 & 4 center (if hitbaker keeps its own stack)
//   kick:false drops every kick hit (if hitbaker keeps its own four on the floor)
export function rubikBar(bar, opts = {}) {
  const { backbeat = true, kick = true } = opts;
  if (silent(bar)) return [];
  const { st } = walk(bar);
  const brk = inBreak(bar), voc = sung(bar), fin = solved(bar), a = arc(bar);
  const hits = [];
  const emit = (voice, beat, gain, salt) => {
    const V = RUBIK_VOICES[voice], kit = kitFor(voice, bar, salt);
    const files = V[kit], f = files[Math.floor(hash(bar, salt, 13) * files.length)];
    gain *= V.level * (kit === "rock" ? V.rockLevel ?? 1 : 1);
    if (V.fade) gain *= Math.max(0.15, 1 - 0.85 * Math.max(0, a - V.at + XF) / (1 - V.at + XF));
    hits.push({ voice, beat, gain: +gain.toFixed(4), kit, sample: f, bus: V.bus, dark: !!V.dark,
      hold: kit === "rock" ? V.rockHold ?? V.hold : V.hold });
  };
  for (const [ri, r] of ROWS.entries()) {
    if (brk && !["hat", "shaker", "brush", "rim", "pedal"].includes(r)) continue;
    if (r === "back" && !backbeat) continue;
    if (r === "kick" && !kick) continue;
    const feel = st.feel[r] ?? "straight", seen = new Set();
    let cells = st.grid[r].map((v, s) => [v, s]).filter(([v]) => v);
    // under the voice: thinner and softer so the words stay clear
    if (voc && r !== "kick" && r !== "back") cells = cells.filter(([v]) => v >= 0.5).slice(0, 6);
    if (brk) cells = cells.filter((_, i) => i % 2 === 0).slice(0, 4);
    for (const [v, s] of cells) {
      const center = (r === "kick" && s === 0) || r === "back";
      let beat = Math.floor(s / 4) + SUB[feel][s % 4];
      const key = beat.toFixed(4);
      if (seen.has(key)) continue;            // tri folds two steps together
      seen.add(key);
      // a hand: centers dead on (the backbeat laid back a hair), the rest ±5 ms
      beat += center ? (r === "back" ? 0.012 : 0) : (hash(bar, s, ri, 11) - 0.5) * 0.02;
      beat = Math.min(Math.max(beat, 0), 3.999);
      let gain = v * (center ? 1 : 0.88 + 0.24 * hash(bar, s, ri, 12));
      if (voc && !center) gain *= 0.72;
      if (brk) gain *= 0.6;
      if (fin && r === "kick") gain *= 1.05;  // the solve lands
      emit(r, beat, gain, ri * 32 + s);
    }
  }
  // the crash: on each phrase's downbeat once the arc is past its point
  if (!brk && bar % 8 === 0 && a >= RUBIK_VOICES.crash.at) emit("crash", 0.004, voc ? 0.8 : 1, 999);
  return hits.sort((x, y) => x.beat - y.beat);
}

export function describeBar(bar) {
  if (silent(bar)) return `${bar}: —`;
  const { moves } = walk(bar);
  const tag = inBreak(bar) ? "break" : sung(bar) ? "sung" : "open";
  const hits = rubikBar(bar);
  const kicks = hits.filter((h) => h.voice === "kick").map((h) => Math.round(h.beat * 4)).join(",");
  const rock = [...new Set(hits.filter((h) => h.kit === "rock" && RUBIK_VOICES[h.voice].rock[0] !== RUBIK_VOICES[h.voice].dance[0]).map((h) => h.voice))].join(",");
  return `${String(bar).padStart(2)} [${tag.padEnd(5)}] arc ${arc(bar).toFixed(2)}  ${moves.join(" · ").padEnd(34)} kick@${(kicks || "—").padEnd(12)} rock: ${rock || "—"}`;
}

// the grid as text, for eyes
export function rubikGrid(bar) {
  const { st } = walk(bar);
  return ROWS.map((r) => `${r.padEnd(6)} ${st.grid[r].map((v, s) => (v ? (v >= 0.75 ? "X" : "x") : s % 4 ? "." : "|")).join("")} ${st.feel[r] ?? ""}`).join("\n");
}
