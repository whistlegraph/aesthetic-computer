// The camera never plants anything. A meadow is a UTC day, a walk is
// that day plus the ticks on which the player pressed the button.
export const version = 1;
export const hz = 60,
  duration = 60 * hz,
  recovery = 24;
export const SUN = 0,
  MOON = 1,
  MIRROR = 2;
const { min, max, imul } = Math;
const clamp = (n, lo, hi) => max(lo, min(hi, n));
export const dateOf = (date = new Date()) => date.toISOString().slice(0, 10);
export function validDay(day) {
  return (
    typeof day === "string" &&
    /^\d{4}-\d\d-\d\d$/.test(day) &&
    Number.isFinite(Date.parse(day)) &&
    dateOf(new Date(day)) === day
  );
}

// Sample by address. More stars, a resize or a missed flower must never
// consume the next flower's random number.
export function noise(n) {
  n = imul(n ^ (n >>> 16), 0x7feb352d);
  n = imul(n ^ (n >>> 15), 0x846ca68b);
  return ((n ^ (n >>> 16)) >>> 0) / 4294967296;
}

function field(seed) {
  const flowers = [];
  let x = 106;
  // One mirror. Give the player a chance to see day and night first.
  const mirror = 3 + Math.floor(noise(seed + 4) * 3);
  for (let id = 0; x < duration * 4 + 1500; id++) {
    const n = seed + id * 17;
    const repeat = id > 1 && flowers[id - 2].kind === flowers[id - 1].kind;
    const kind =
      id === 0
        ? SUN
        : id === 1
          ? MOON
          : id === mirror
            ? MIRROR
            : repeat
              ? 1 - flowers[id - 1].kind
              : noise(n + 1) < 0.53
                ? SUN
                : MOON;
    flowers.push({
      id,
      kind,
      x,
      height: 124 + Math.floor(noise(n + 2) * 45),
      phase: Math.floor(noise(n + 3) * 120),
    });
    x += id === 0 ? 334 : 258 + Math.floor(noise(n + 5) * 133);
  }
  return flowers;
}

export function fresh(day = dateOf(), replay = null) {
  if (!validDay(day)) throw Error("Invalid flower day");
  const seed = Date.parse(day) / 86400000;
  return {
    day,
    seed,
    flowers: field(seed),
    replay,
    tick: 0,
    started: false,
    steps: 0,
    mood: 0,
    first: 0,
    taps: [],
    marks: [],
    missed: -100,
    plucked: -100,
    night: 0,
    dark: false,
    sunrise: -1,
    regrowth: null,
    mirrorUntil: -1,
  };
}

// Let the Mirror reach her mouth before turning the meadow over.
export const mirrored = (g) => g.tick >= g.mirrorUntil - 8 * hz && g.tick < g.mirrorUntil;
export const finished = (g) => g.tick === duration;
export const moodWord = (g) =>
  g.mood < -55
    ? "grieving"
    : g.mood < -15
      ? "searching"
      : g.mood < 24
        ? "hungry"
        : g.mood < 63
          ? "bright"
          : "furious";
export const travel = (g) => g.steps / 16;
export const lastTap = (g) => g.taps.at(-1) ?? -100;

// A small integer sway table, shared by her eye, fingertips and the hit test.
export function bloomX(g, flower) {
  const wave = Math.abs(((g.tick + flower.phase) % 120) - 60);
  return flower.x - travel(g) + (wave - 30) / 6;
}

export function reachable(g) {
  if (finished(g) || g.tick - lastTap(g) < recovery) return;
  for (let i = g.first; i < g.flowers.length; i++) {
    const flower = g.flowers[i];
    const x = bloomX(g, flower);
    if (x > 145) return;
    if (x >= 22 && flower.picked === undefined) return flower;
  }
}

function press(g) {
  if (finished(g) || g.tick - lastTap(g) < recovery) return;
  const flower = reachable(g);
  g.taps.push(g.tick);
  g.started = true;
  if (!flower) {
    g.missed = g.tick;
    return { miss: true };
  }
  const { id, kind, height } = flower;
  flower.picked = g.plucked = g.tick;
  if (kind === SUN) {
    g.sunrise = g.tick + hz;
    g.mood = min(100, g.mood + 29);
  } else if (kind === MOON) {
    g.mood = max(-100, g.mood - 32);
  } else {
    g.mirrorUntil = g.tick + 13 + 8 * hz;
    g.mood = -g.mood;
  }
  const x = bloomX(g, flower);
  // The point in her reach chooses the turn and size of the print.
  // Keep the previous blossom inside it, even if the sky later changes.
  const mark = {
    id,
    kind,
    height,
    x,
    tick: g.tick,
    reverse: kind === MIRROR || mirrored(g),
    previous: g.marks.at(-1)?.kind,
    mood: g.mood,
    turn: (x - 82) / 65,
    size: 1 - Math.abs(x - 80) / 152,
  };
  g.marks.push(mark);
  return mark;
}

export function bite(g) {
  if (!g.replay) return press(g);
}

export function advance(g) {
  if (!g.started || finished(g)) return;
  g.tick++;
  if (g.tick % 24 === 0) g.mood -= Math.sign(g.mood);
  const stride = 46 + Math.trunc(g.mood / 7);
  g.steps += g.tick - g.missed < 20 ? Math.floor(stride / 2) : stride;
  if (g.sunrise === g.tick && g.dark) {
    g.dark = false;
    // Sun's aftermath. A Moon grows back behind her, outside her reach.
    g.regrowth = { tick: g.tick, at: travel(g) };
  }
  const here = travel(g);
  while (g.flowers[g.first].x < here - 100) g.first++;
  for (let i = g.first; g.flowers[i]?.x <= here + 166; i++) {
    const f = g.flowers[i];
    // The Moon casts its shadow ahead of the stem. Walking over the
    // shadow suffices, even if you leave the flower alone.
    if (f.kind === MOON && !f.crossed) {
      f.crossed = true;
      g.dark = true;
    }
  }
  g.night = clamp(g.night + (g.dark ? 1 : -1), 0, 30);
  if (g.replay?.taps[g.taps.length] === g.tick) return press(g);
}

export function record(g) {
  return { format: "ac.flowerdemo", build: version, day: g.day, taps: [...g.taps] };
}

export function validDemo(demo) {
  return (
    demo?.format === "ac.flowerdemo" &&
    demo.build === version &&
    validDay(demo.day) &&
    Array.isArray(demo.taps) &&
    demo.taps[0] === 0 &&
    demo.taps.length <= Math.ceil(duration / recovery) &&
    Array.from(demo.taps).every(
      (n, i, a) => Number.isInteger(n) && n < duration && (!i || n - a[i - 1] >= recovery),
    )
  );
}

export function watch(demo) {
  if (!validDemo(demo)) throw Error("Invalid flower replay");
  const g = fresh(demo.day, demo);
  press(g);
  return g;
}

// Two base-36 digits fit only 1,296 ticks, so store gaps as words.
export function address(demo) {
  const rhythm = demo.taps.map((t, i) => (t - (demo.taps[i - 1] || 0)).toString(36));
  return "flower-eater~" + demo.day + "~v" + version + "-" + rhythm.join("-");
}

export function decode(day, word) {
  if (typeof word !== "string" || word.length > 640 || !/^v1-0(?:-[a-z0-9]{1,3})*$/.test(word))
    return;
  let tick = 0;
  const taps = word
    .slice(3)
    .split("-")
    .map((s) => (tick += parseInt(s, 36)));
  const demo = { format: "ac.flowerdemo", build: version, day, taps };
  if (validDemo(demo)) return demo;
}
