// 🌧️ rax's weather, told to the Roblox raX room (roblox/titles/rax), so the
// same rain falls there at the same moment (2027-01-01, @jeffrey: "can we make
// sure we match weather").
//
// What crosses is the reading and nothing else: the numbers a page gets from
// /weather (weather.mjs `read`), and how far Los Angeles's clock stands from
// UTC, since a Roblox server cannot ask what the hour is there. The
// passing fronts and gusts are not sent. Each screen there works them out, as
// each page here does, with weatherAt on the same clock: whole seconds since
// 1970 (client.mjs `second`, from roomUTC; in Roblox the server's own time).
//
// It goes the way the trampoline's boards do (cross-tricks.mjs): this process
// writes one item of the universe's memory-store sorted map "rax" with the
// Open Cloud key, and the Roblox servers read it (src/server/Weather.luau).
// The game asks nothing of the web.
//   weather-web     written here after each asking, read by the Roblox servers
// A line is "0.2 0 0.75 3.1 6.2 270 0.2882 0.7035 -28800 1798800000":
//   rain snow cloud wind gust from rise set shift at
// The item lives 25 minutes, and a line that old is refused, so a rax that has
// stopped leaves the room with no weather. With no key this does nothing.
// (Where things are in the room, when that crosses, is another item of its
// own. This one stays the weather's.)
import { CLEAR } from './weather.mjs';
import { clock, DAY_MS } from './sky.mjs';
import { ITEMS } from './cross-tricks.mjs';

export const WEATHER_KEY = 'weather-web';
export const WEATHER_FRESH = 1500; // seconds a line lives, and is believed (two askings and a half)
// A number of the line: its name, the least and most it can be, and its decimals.
// (rise and set are the hours sky.mjs sunTimes takes; wind and gust are metres a second.)
export const WEATHER_FIELDS = Object.freeze([
  ['rain', 0, 1, 2], ['snow', 0, 1, 2], ['cloud', 0, 1, 2], ['wind', 0, 80, 1], ['gust', 0, 80, 1], ['from', 0, 360, 0],
  ['rise', 0.1, 0.45, 4], ['set', 0.55, 0.95, 4], ['shift', -50400, 50400, 0], ['at', 1e9, 9e9, 0],
].map(Object.freeze));

// Los Angeles's clock less UTC, in whole seconds (sky.mjs `clock` is that place's day, 0 to 1).
export function zoneSeconds(now = Date.now()) {
  const day = DAY_MS / 1000, apart = Math.round((clock(now) * DAY_MS - (((now % DAY_MS) + DAY_MS) % DAY_MS)) / 1000);
  return ((((apart + day / 2) % day) + day) % day) - day / 2;
}

// A reading → its line, or '' when any number of it is not one the room would take.
// A sunrise or sunset sky.mjs would not keep is sent as the six and six it keeps instead.
export function weatherLine(reading, now = Date.now(), shift = zoneSeconds(now)) {
  const kept = reading?.rise > 0.1 && reading.rise < 0.45 && reading.set > 0.55 && reading.set < 0.95;
  const told = { ...reading, ...(!kept && { rise: CLEAR.rise, set: CLEAR.set }), shift, at: Math.floor(now / 1000) };
  const parts = [];
  for (const [name, least, most, decimals] of WEATHER_FIELDS) {
    const n = told[name];
    if (typeof n !== 'number' || !Number.isFinite(n) || n < least || n > most) return '';
    parts.push(String(+n.toFixed(decimals)));
  }
  return parts.join(' ');
}

// A line, read back: { rain, …, at }, or null. Ten plain numbers, each in its range, or nothing.
// With `now` (ms) a line older than WEATHER_FRESH, or from five minutes ahead, is nothing too.
export function readWeatherLine(text, now = null) {
  if (typeof text !== 'string' || text.length > 120) return null;
  const tokens = text.split(' ');
  if (tokens.length !== WEATHER_FIELDS.length) return null;
  const reading = {};
  for (let i = 0; i < tokens.length; i++) {
    const [name, least, most] = WEATHER_FIELDS[i];
    if (!/^-?\d{1,10}(\.\d{1,4})?$/.test(tokens[i])) return null;
    const n = Number(tokens[i]);
    if (!Number.isFinite(n) || n < least || n > most) return null;
    reading[name] = n;
  }
  if (now !== null && (now / 1000 - reading.at > WEATHER_FRESH || reading.at - now / 1000 > 300)) return null;
  return reading;
}

// `weather()` is the reading rax holds now (server.mjs `weather`). → { turn() }: writes its line.
export function createWeatherCross({ key = process.env.ROBLOX_API_KEY, weather = () => null, fetch = globalThis.fetch, now = Date.now, shift = zoneSeconds } = {}) {
  return {
    async turn() {
      if (!key) return false;
      const at = now(), line = weatherLine(weather(), at, shift(at));
      if (!line) return false;
      try {
        const r = await fetch(ITEMS + WEATHER_KEY + '?allowMissing=true', { method: 'PATCH',
          headers: { 'x-api-key': key, 'Content-Type': 'application/json' }, signal: AbortSignal.timeout(10000),
          body: JSON.stringify({ value: line, ttl: WEATHER_FRESH + 's' }) });
        return r.ok;
      } catch { return false; }
    },
  };
}
