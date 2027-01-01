// The room's weather, out of rax's own modules: what a line from rax holds and how long it is believed
// (rax/cross-weather.mjs), the sky with no reading (rax/weather.mjs CLEAR) and how many pictures its day has
// (rax/sky.mjs STEPS), as src/shared/WeatherBaked.luau; and rax's own answers for a spread of readings and
// seconds (weatherAt, air.mjs heading, sky.mjs skyOf and stepOf), as tests/weather-cases.luau, which
// tests/weather.luau holds src/shared/Weather.luau to. weatherAt's own numbers are written in its lines and
// cannot be taken from it, so Weather.luau carries them by hand and these answers say when it has fallen behind.
//   node roblox/titles/rax/weather.mjs
import { writeFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { CLEAR, weatherAt } from '../../../rax/weather.mjs';
import { skyOf, stepOf, STEPS } from '../../../rax/sky.mjs';
import { heading } from '../../../rax/air.mjs';
import { WEATHER_KEY, WEATHER_FRESH, WEATHER_FIELDS, weatherLine } from '../../../rax/cross-weather.mjs';

const n = v => String(Math.round(v * 1e12) / 1e12);
const NAMES = ['rain', 'snow', 'cloud', 'wind', 'gust', 'from', 'rise', 'set'];
const table = o => `{ ${NAMES.map(k => `${k} = ${n(o[k])}`).join(', ')} }`;

export const baked = () => `-- Made by weather.mjs from rax/cross-weather.mjs, rax/weather.mjs and rax/sky.mjs. Do not edit.
--   key       the item of the room's memory map that rax writes its reading to
--   fresh     seconds a line is believed
--   fields    a number of the line, in its order: its name, the least and the most it can be
--   clear     the sky with no reading · steps: the pictures of the sky in a day
return {
	key = ${JSON.stringify(WEATHER_KEY)}, fresh = ${WEATHER_FRESH}, steps = ${STEPS},
	fields = { ${WEATHER_FIELDS.map(([name, least, most]) => `{ ${JSON.stringify(name)}, ${least}, ${most} }`).join(', ')} },
	clear = ${table(CLEAR)},
}
`;

// Readings: none, a shower, a downpour in a gale, snow, snow with rain reported too, an overcast calm.
const BASES = [CLEAR,
  { rain: 0.2, snow: 0, cloud: 0.75, wind: 3.1, gust: 6.2, from: 270, rise: 0.2882, set: 0.7035, at: 0 },
  { rain: 1, snow: 0, cloud: 1, wind: 17.4, gust: 29, from: 12, rise: 0.2306, set: 0.8361, at: 0 },
  { rain: 0, snow: 0.58, cloud: 0.9, wind: 1.2, gust: 1.2, from: 355, rise: 0.29, set: 0.7, at: 0 },
  { rain: 0.6, snow: 0.25, cloud: 0.4, wind: 8, gust: 5, from: 181, rise: 0.25, set: 0.75, at: 0 },
  { rain: 0, snow: 0, cloud: 1, wind: 0, gust: 0, from: 0, rise: 0.3, set: 0.6, at: 0 }];
// Seconds since 1970: the day this was written, a fortnight of odd moments after it, and small ones.
const SECONDS = [0, 1, 97, 1798848000, 1798848001, 1798851777, 1799000043, 1799999999, 1800123456, 1830000211];
const CLOCKS = [0, 0.1, 0.2499, 0.25, 0.3, 0.5, 0.7, 0.75, 0.9, 0.9999];

export const cases = () => `-- Made by weather.mjs: rax's own answers (weather.mjs weatherAt, air.mjs heading, sky.mjs skyOf and stepOf). Do not edit.
return {
	-- a reading, a second, what weatherAt makes of them, and where that wind blows to (rax's x and z)
	at = {
${BASES.flatMap(base => SECONDS.map(s => { const w = weatherAt(base, s), to = heading(w); return `\t\t{ ${table(base)}, ${s}, ${table(w)}, ${n(to.x)}, ${n(to.z)} },`; })).join('\n')}
	},
	-- the place's clock, its sunrise and sunset, the sky's hour, and which of the day's pictures that is
	sky = {
${BASES.flatMap(base => CLOCKS.map(c => `\t\t{ ${n(c)}, ${n(base.rise)}, ${n(base.set)}, ${n(skyOf(c, base.rise, base.set))}, ${stepOf(skyOf(c, base.rise, base.set))} },`)).join('\n')}
	},
	-- a line as rax writes it, and the reading in it
	lines = {
${BASES.map((base, i) => { const line = weatherLine(base, (1798848000 + i) * 1000, i % 2 ? -25200 : -28800); return `\t\t{ ${JSON.stringify(line)}, ${table(base)}, ${i % 2 ? -25200 : -28800}, ${1798848000 + i} },`; }).join('\n')}
	},
}
`;

export const FILES = { 'src/shared/WeatherBaked.luau': baked, 'tests/weather-cases.luau': cases };
if (process.argv[1] === fileURLToPath(import.meta.url))
  for (const [file, make] of Object.entries(FILES)) writeFileSync(new URL('./' + file, import.meta.url), make());
