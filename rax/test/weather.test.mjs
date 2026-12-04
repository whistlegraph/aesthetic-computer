// 🌧️ Open-Meteo's answer as what the room draws.
import test from 'node:test';
import assert from 'node:assert/strict';
import { read, CLEAR, weatherAt } from '../weather.mjs';

const answer = (precipitation, weather_code, snowfall = precipitation.map(() => 0)) => ({
  current: { cloud_cover: 100, wind_speed_10m: 18, wind_gusts_10m: 36, wind_direction_10m: 200 },
  minutely_15: { time: precipitation.map((_, i) => `t${i}`), precipitation, snowfall, weather_code },
});

test('a dry sky has no rain, and its cloud and wind are told', () => {
  const w = read(answer([0, 0, 0], [3, 3, 3]), 5);
  assert.deepEqual(w, { rain: 0, snow: 0, cloud: 1, wind: 5, gust: 10, from: 200, rise: 0.25, set: 0.75, at: 5 });
  const day = read({ ...answer([0], [3]), daily: { sunrise: ['2026-11-19T06:29'], sunset: ['2026-11-19T16:46'] } });
  assert.deepEqual([day.rise, day.set], [0.2701, 0.6986], 'the real sun\'s hours, as shares of the day');
});

test('a shower in the last half hour still falls, harder the more came down', () => {
  const light = read(answer([0.1, 0, 0], [51, 3, 3])).rain, heavy = read(answer([4.2, 2.9, 0], [65, 65, 3])).rain;
  assert.ok(light > 0 && light < 0.4 && heavy === 1, `${light}, ${heavy}`);
});

test('snow falls as snow, not rain, and nothing heard is a clear sky', () => {
  const w = read(answer([1, 1, 1], [73, 73, 73], [0.6, 0.4, 0]));
  assert.ok(w.snow > 0 && w.rain === 0);
  assert.deepEqual({ ...read(null, 0) }, { ...CLEAR });
});

test('a passing front is shared on join, moves smoothly, and preserves snow and daylight', () => {
  const base = { ...CLEAR, cloud: .8, wind: 2, gust: 5, rise: .3 };
  const minutes = Array.from({ length: 420 }, (_, s) => weatherAt(base, 1700000000 + s));
  assert.deepEqual(minutes[180], weatherAt({ ...base }, 1700000180));
  assert.ok(minutes.some(w => w.rain === 0) && minutes.some(w => w.rain > .15));
  for (const [i, w] of minutes.entries()) {
    assert.ok(w.gust >= w.wind && w.cloud <= 1 && w.rise === .3);
    if (i) assert.ok(Math.abs(w.rain - minutes[i-1].rain) < .04);
  }
  assert.ok(weatherAt({ ...base, snow: .8 }, 1700000180).snow > 0);
  assert.equal(weatherAt({ ...base, snow: .8 }, 1700000180).rain, 0);
});
