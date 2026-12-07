// dates, 2026.12.07
// The slot engine behind aesthetic.computer/dates: weekly hours and date
// overrides from dates-config.mjs, minus busy time, cut into bookable starts.
// Pure: no network and no clock of its own, so the caller passes `now` and
// the busy blocks. Time zones go through Intl, which knows the DST rules.

import CONFIG from "./dates-config.mjs";

export { CONFIG };

const MIN = 60000;
const HOUR = 60 * MIN;
const WEEKDAYS = ["sun", "mon", "tue", "wed", "thu", "fri", "sat"];
const SLUG = /^[a-z0-9-]{1,24}$/;

// Intl formatters are slow to build, so each zone's is built once.
const formats = new Map();
function wallParts(t, tz) {
  if (!formats.has(tz)) {
    formats.set(tz, new Intl.DateTimeFormat("en-US", {
      timeZone: tz, hourCycle: "h23",
      year: "numeric", month: "2-digit", day: "2-digit",
      hour: "2-digit", minute: "2-digit", second: "2-digit",
    }));
  }
  const parts = formats.get(tz).formatToParts(new Date(t));
  return Object.fromEntries(parts.map(({ type, value }) => [type, +value]));
}

// Minutes east of UTC that `tz` is at instant `t`.
export function offset(t, tz) {
  const p = wallParts(t, tz);
  const wall = Date.UTC(p.year, p.month - 1, p.day, p.hour, p.minute, p.second);
  return Math.round((wall - Math.floor(t / 1000) * 1000) / MIN);
}

// The instant of wall-clock `date` ("2026-12-08") and `time` ("10:00") in
// `tz`. The second pass corrects a first guess made across a DST change.
export function instant(date, time, tz) {
  const [y, m, d] = date.split("-").map(Number);
  const [h, mi] = time.split(":").map(Number);
  const wall = Date.UTC(y, m - 1, d, h, mi);
  return wall - offset(wall - offset(wall, tz) * MIN, tz) * MIN;
}

// The calendar date ("2026-12-08") that instant `t` falls on in `tz`.
export function dateIn(t, tz) {
  const p = wallParts(t, tz);
  return `${p.year}-${String(p.month).padStart(2, "0")}-${String(p.day).padStart(2, "0")}`;
}

export function addDays(date, n) {
  const [y, m, d] = date.split("-").map(Number);
  return new Date(Date.UTC(y, m - 1, d + n)).toISOString().slice(0, 10);
}

const weekday = (date) => WEEKDAYS[new Date(date + "T00:00:00Z").getUTCDay()];

// The open windows on `date`, as [startMs, endMs] pairs.
export function windows(date, config = CONFIG) {
  const hours = config.overrides?.[date] ?? config.weekly?.[weekday(date)] ?? [];
  return hours.map(([a, b]) => [instant(date, a, config.tz), instant(date, b, config.tz)]);
}

export function typeOf(slug, config = CONFIG) {
  if (!SLUG.test(slug || "") || !Object.hasOwn(config.types, slug)) return null;
  return { slug, ...config.types[slug] };
}

// What the public may see of the types.
export function publicTypes(config = CONFIG) {
  return Object.entries(config.types).map(([slug, t]) => ({ slug, title: t.title, minutes: t.minutes }));
}

// The span a busy query must cover so `slots` sees every conflict, padded
// past midnight on both ends for buffers.
export function span(now, config = CONFIG) {
  const first = dateIn(now, config.tz);
  return {
    from: instant(first, "00:00", config.tz) - 12 * HOUR,
    to: instant(addDays(first, config.horizon), "00:00", config.tz) + 12 * HOUR,
  };
}

// Bookable starts (ISO, UTC) for a type, from `now` to the horizon. `busy` is
// [{ start, end }] in anything Date.parse reads; only those two fields count.
export function slots({ type, busy = [], now = Date.now(), config = CONFIG }) {
  const len = type.minutes * MIN;
  const step = (type.step || type.minutes) * MIN;
  const before = (type.before || 0) * MIN;
  const after = (type.after || 0) * MIN;
  const earliest = now + (config.notice || 0) * MIN;
  const blocks = busy.map(({ start, end }) => [Date.parse(start), Date.parse(end)]);
  const first = dateIn(now, config.tz);
  const out = [];
  for (let i = 0; i < config.horizon; i++) {
    for (const [open, close] of windows(addDays(first, i), config)) {
      for (let s = open; s + len <= close; s += step) {
        if (s < earliest) continue;
        const a = s - before, b = s + len + after;
        if (blocks.some(([bs, be]) => bs < b && be > a)) continue;
        out.push(new Date(s).toISOString());
      }
    }
  }
  return out;
}
