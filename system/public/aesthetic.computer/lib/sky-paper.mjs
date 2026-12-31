// 🌤️ Sky paper: the prompt's colours under rax's sky over ZIP 90026.
// The sky keys are rax/sky.mjs's own (change them together), and the day is
// stretched to the real sunrise and sunset /rax/weather reports. The inks are
// Slab's terminal palettes (~/.local/share/slab/state/theme.json), so the
// prompt wears the colours of the menu bar and the terminals beside it.

const rgb = (n) => [(n >> 16) & 255, (n >> 8) & 255, n & 255];
export const mix = (a, b, k) => a.map((v, i) => Math.round(v + (b[i] - v) * k));
const clamp = (v) => Math.min(1, Math.max(0, v));

// rax/sky.mjs: overhead, part-way down and at the horizon.
const NIGHT = { zenith: 0x0b0d1a, mid: 0x11152a, horizon: 0x1a1f3a };
const DAWN = { zenith: 0x3b4a7a, mid: 0xd98a8a, horizon: 0xffc48a };
const DAY = { zenith: 0x6fa8e6, mid: 0x9ec4e9, horizon: 0xcfe3f5 };
const DUSK = { zenith: 0x2f3566, mid: 0xc86a8a, horizon: 0xff9e6a };

// Slab's palettes: ground, ink and cursor.
const SLAB = {
  blank: { ground: [0, 0, 10], ink: [201, 233, 255], cursor: [167, 195, 232] },
  stale: { ground: [57, 5, 22], ink: [219, 163, 196], cursor: [219, 78, 99] },
  interrupted: { ground: [28, 11, 70], ink: [181, 179, 255], cursor: [134, 86, 255] },
  rendering: { ground: [30, 7, 36], ink: [207, 171, 250], cursor: [194, 70, 188] },
  working: { ground: [2, 47, 24], ink: [134, 249, 219], cursor: [47, 241, 143] },
};

// Night wears Slab's blank, dawn its rose, day its violet, dusk its magenta.
const KEYS = [
  [0, NIGHT, SLAB.blank], [0.21, NIGHT, SLAB.blank], [0.25, DAWN, SLAB.stale],
  [0.31, DAY, SLAB.interrupted], [0.69, DAY, SLAB.interrupted],
  [0.75, DUSK, SLAB.rendering], [0.79, NIGHT, SLAB.blank], [1, NIGHT, SLAB.blank],
];

// A place's own clock, 0 (midnight) to 1. Los Angeles (90026) unless told.
const clocks = new Map();
export function zoneClock(now = Date.now(), zone = "America/Los_Angeles") {
  let format = clocks.get(zone);
  if (!format) clocks.set(zone, format = new Intl.DateTimeFormat("en-GB", {
    timeZone: zone, hourCycle: "h23", hour: "2-digit", minute: "2-digit", second: "2-digit",
  }));
  const [h, m, s] = format.format(now).split(":").map(Number);
  return (h * 3600 + m * 60 + s) / 86400;
}
export const laClock = (now = Date.now()) => zoneClock(now);

// The clock stretched so the real sunrise is 0.25 and the real sunset 0.75.
export function skyPhase(clock, rise = 0.25, set = 0.75) {
  if (!(rise > 0.1 && rise < 0.45 && set > 0.55 && set < 0.95)) rise = 0.25, set = 0.75;
  if (clock < rise) return (0.25 * clock) / rise;
  if (clock < set) return 0.25 + (0.5 * (clock - rise)) / (set - rise);
  return 0.75 + (0.25 * (clock - set)) / (1 - set);
}

function keyed(t) {
  let k = 0;
  while (k < KEYS.length - 2 && t >= KEYS[k + 1][0]) k++;
  const [t0, a, sa] = KEYS[k], [t1, b, sb] = KEYS[k + 1];
  const f = clamp((t - t0) / (t1 - t0));
  const sky = {};
  for (const part of ["zenith", "mid", "horizon"]) sky[part] = mix(rgb(a[part]), rgb(b[part]), f);
  const slab = {};
  for (const part of ["ground", "ink", "cursor"]) slab[part] = mix(sa[part], sb[part], f);
  return { sky, slab };
}

// WCAG contrast between two colours.
const lum = (c) => {
  const [r, g, b] = c.map((v) => { v /= 255; return v <= 0.03928 ? v / 12.92 : ((v + 0.055) / 1.055) ** 2.4; });
  return 0.2126 * r + 0.7152 * g + 0.0722 * b;
};
export const contrast = (a, b) => { const x = lum(a), y = lum(b); return (Math.max(x, y) + 0.05) / (Math.min(x, y) + 0.05); };

// Push `paper` toward `toward` until `ink` reads on it.
function settle(paper, ink, toward, ratio) {
  let p = paper;
  for (let i = 0; i < 20 && contrast(p, ink) < ratio; i++) p = mix(p, toward, 0.12);
  return p;
}

const grey = (c) => { const y = Math.round(0.3 * c[0] + 0.59 * c[1] + 0.11 * c[2]); return [y, y, y]; };

// A weather reading counts for an hour.
const fresh = (weather, now) => (weather && Number.isFinite(weather.at) && now - weather.at < 3_600_000 ? weather : null);

// The paper for this moment: a gradient (top, bottom), the inks for the
// prompt's scheme and what the weather is doing, for the screen effects.
export function skyPaper(weather, dark, now = Date.now(), zone) {
  const w = fresh(weather, now);
  const clock = zoneClock(now, zone);
  const phase = skyPhase(clock, w?.rise, w?.set);
  const { sky, slab } = keyed(phase);
  const cloud = clamp(w?.cloud ?? 0), rain = clamp(w?.rain ?? 0), snow = clamp(w?.snow ?? 0);
  const overcast = clamp(cloud * 0.55 + rain * 0.25);

  let top, bottom, text, block;
  if (dark) {
    top = mix(mix(sky.zenith, slab.ground, 0.35), slab.ink, 0.08);
    bottom = mix(mix(sky.horizon, slab.ground, 0.45), slab.ink, 0.06);
    text = mix(slab.ink, [255, 255, 255], 0.15);
    block = slab.cursor;
    if (rain) block = mix(block, SLAB.working.cursor, rain * 0.6);
    if (snow) block = mix(block, SLAB.blank.ink, snow * 0.7);
  } else {
    const moon = mix([255, 255, 255], SLAB.blank.ink, 0.35); // Never plain white: Slab's pale blue tints it.
    // A light page stays light blue after dark: the dimmer the sky, the more of day's it borrows.
    const dim = clamp(1 - Math.max(...sky.zenith) / 230) * 0.8;
    top = mix(mix(sky.zenith, rgb(DAY.zenith), dim), moon, 0.72);
    bottom = mix(mix(sky.horizon, rgb(DAY.horizon), dim), moon, 0.6);
    text = mix(slab.ground, [0, 0, 0], 0.15);
    block = mix(slab.cursor, slab.ground, 0.3);
  }
  // Cloud and rain grey the sky.
  top = mix(top, grey(top), overcast);
  bottom = mix(bottom, grey(bottom), overcast);
  if (rain && dark) top = mix(top, [12, 24, 30], rain * 0.25), bottom = mix(bottom, [12, 24, 30], rain * 0.25);

  const toward = dark ? [0, 0, 0] : [255, 255, 255];
  top = settle(top, text, toward, 7);
  bottom = settle(bottom, text, toward, 7);
  const background = mix(top, bottom, 0.5);
  if (contrast(block, background) < 3) block = dark ? mix(block, [255, 255, 255], 0.4) : mix(block, [0, 0, 0], 0.4);

  const night = phase < 0.23 || phase > 0.77;
  const stars = dark ? clamp(night ? 1 - overcast * 1.4 : 0) : 0;
  return {
    phase, dark, top, bottom, background, text, block,
    prompt: [...block, dark ? 230 : 255],
    guideline: [...block, dark ? 45 : 70],
    highlight: dark ? mix(slab.ink, [0, 0, 0], 0.55) : mix(top, slab.cursor, 0.25),
    weather: {
      cloud, rain, snow, stars,
      wind: Number.isFinite(w?.wind) ? w.wind : 0,
      from: Number.isFinite(w?.from) ? w.from : 270,
      drop: dark ? mix(slab.ink, top, 0.35) : mix(text, top, 0.55),
      flake: dark ? [235, 242, 255] : mix(sky.zenith, [255, 255, 255], 0.2),
      cloudInk: dark ? mix(slab.ink, top, 0.7) : [255, 255, 255],
    },
  };
}

// Sky darkness for the whole page: night there, or a storm.
export function skyIsDark(weather, now = Date.now(), zone) {
  const w = fresh(weather, now);
  const clock = zoneClock(now, zone);
  const night = clock < (w?.rise ?? 0.25) || clock >= (w?.set ?? 0.75);
  const storm = (w?.cloud ?? 0) >= 0.85 && ((w?.rain ?? 0) >= 0.25 || (w?.snow ?? 0) >= 0.25);
  return night || storm;
}
