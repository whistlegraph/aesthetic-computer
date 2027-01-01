// 🌧️ rax's weather, told to the Roblox room as one line of numbers (cross-weather.mjs).
import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { execFileSync } from 'node:child_process';
import { readFileSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { CLEAR, weatherAt } from '../weather.mjs';
import { clock } from '../sky.mjs';
import { WEATHER_KEY, WEATHER_FRESH, WEATHER_FIELDS, weatherLine, readWeatherLine, zoneSeconds, createWeatherCross } from '../cross-weather.mjs';
import { createRaxServer } from '../server.mjs';
import { FILES } from '../../roblox/titles/rax/weather.mjs';

const NOW = 1798848000000; // 2027-01-01 16:00 in Los Angeles
const shower = { rain: 0.2, snow: 0, cloud: 0.75, wind: 3.1, gust: 6.2, from: 270, rise: 0.2882, set: 0.7035, at: NOW - 5000 };
const title = at => fileURLToPath(new URL('../../roblox/titles/rax/' + at, import.meta.url));

// Roblox's memory-store map, standing in: what is kept under each key, and every call made.
function roblox(items = {}) {
  const calls = [];
  const fetch = async (url, options = {}) => {
    const id = String(url).split('/items/')[1].split('?')[0];
    calls.push({ id, method: options.method || 'GET', key: options.headers?.['x-api-key'], url: String(url), body: options.body && JSON.parse(options.body) });
    if (options.method === 'PATCH') { items[id] = JSON.parse(options.body).value; return new Response('{}'); }
    return id in items ? Response.json({ value: items[id] }) : new Response('{}', { status: 404 });
  };
  return { fetch, calls, items };
}

test('a line is the reading, the zone and the moment, and reads back as them', () => {
  const line = weatherLine(shower, NOW, -28800);
  assert.equal(line, '0.2 0 0.75 3.1 6.2 270 0.2882 0.7035 -28800 1798848000');
  assert.deepEqual(readWeatherLine(line, NOW), { ...shower, shift: -28800, at: NOW / 1000 });
  assert.equal(weatherLine(CLEAR, NOW, -25200), '0 0 0 0 0 270 0.25 0.75 -25200 1798848000', 'no reading is a line too: a page of rax has its fronts over a clear sky');
  assert.equal(weatherLine({ ...shower, rise: 0.05, set: 0.99 }, NOW, 0).split(' ').slice(6, 8).join(' '), '0.25 0.75', 'a sunrise sky.mjs would not keep is its six and six');
  for (const bad of [null, {}, { ...shower, wind: 200 }, { ...shower, rain: NaN }, { ...shower, cloud: '0.5' }, { ...shower, from: -4 }, { ...shower, gust: Infinity }])
    assert.equal(weatherLine(bad, NOW, -28800), '', 'a reading the room would not take writes no line');
  assert.equal(weatherLine(shower, NOW, 99999), '');
  // The fronts are worked out of what was read exactly as out of what was written.
  const { shift, at, ...read } = readWeatherLine(line);
  assert.deepEqual(weatherAt({ ...read, at: 0 }, 1798848123), weatherAt({ ...shower, at: 0 }, 1798848123));
});

test('only ten plain numbers in their ranges are a line, and not an old one', () => {
  const line = weatherLine(shower, NOW, -28800);
  assert.equal(WEATHER_FIELDS.length, 10);
  for (const bad of [null, 42, {}, '', 'hello', line + ' 1', line.slice(0, -11), ' ' + line, line + ' ', line.replace(' ', '  '), line.replace(' ', '\n'), line.replace('270', '@ada'),
    line.replace(/^0.2/, '2'), line.replace(/^0.2/, '-0.2'), line.replace(/^0.2/, 'NaN'), line.replace(/^0.2/, '1e-1'), line.replace(/^0.2/, '0x1'), line.replace(/^0.2/, '0.20000'), line.replace(/^0.2/, '.2'),
    line.replace('3.1', '81'), line.replace('270', '361'), line.replace('0.2882', '0.5'), line.replace('0.7035', '0.5'), line.replace('-28800', '-99999'), line.replace(/\d+$/, '12'), '1 '.repeat(300)])
    assert.equal(readWeatherLine(bad), null, `not a line: ${bad}`);
  assert.ok(readWeatherLine(line, NOW + WEATHER_FRESH * 1000));
  assert.equal(readWeatherLine(line, NOW + (WEATHER_FRESH + 1) * 1000), null, 'a line is believed as long as its item lives');
  assert.equal(readWeatherLine(line, NOW - 301000), null, 'nor one from ahead of the clock');
});

test('the zone is Los Angeles\'s clock less UTC, in whole seconds', () => {
  assert.equal(zoneSeconds(Date.UTC(2027, 0, 1, 12)), -8 * 3600);
  assert.equal(zoneSeconds(Date.UTC(2027, 6, 1, 3)), -7 * 3600);
  for (const now of [NOW, NOW + 7777777, Date.UTC(2027, 6, 1, 3, 4, 5)])
    assert.ok(Math.abs(clock(now) - ((((now / 1000 + zoneSeconds(now)) % 86400) + 86400) % 86400) / 86400) < 1e-9, 'the room\'s clock from the line is sky.mjs\'s');
});

test('a turn writes the reading rax holds, with the key, to live as long as it is believed', async () => {
  const there = roblox();
  let held = shower, clockNow = NOW;
  const cross = createWeatherCross({ key: 'k', weather: () => held, fetch: there.fetch, now: () => clockNow, shift: () => -28800 });
  assert.equal(await cross.turn(), true);
  const wrote = there.calls[0];
  assert.deepEqual([there.calls.length, wrote.method, wrote.id, wrote.key], [1, 'PATCH', WEATHER_KEY, 'k']);
  assert.deepEqual(wrote.body, { value: '0.2 0 0.75 3.1 6.2 270 0.2882 0.7035 -28800 1798848000', ttl: '1500s' });
  assert.ok(wrote.url.endsWith('/universes/10798286987/memory-store/sorted-maps/rax/items/weather-web?allowMissing=true'));
  clockNow += 600000;
  await cross.turn();
  assert.equal(there.items[WEATHER_KEY].split(' ').pop(), '1798848600', 'the same reading is written again at the next asking, so its line does not run out');
  held = { ...shower, wind: NaN };
  assert.equal(await cross.turn(), false);
  assert.equal(there.calls.length, 2, 'a reading that is not numbers is not written');
});

test('with no key nothing is asked, and a failure is only a line not written', async () => {
  const there = roblox();
  assert.equal(await createWeatherCross({ key: '', weather: () => shower, fetch: there.fetch }).turn(), false);
  assert.equal(there.calls.length, 0);
  assert.equal(await createWeatherCross({ key: 'k', weather: () => shower, fetch: () => Promise.reject(new Error('down')) }).turn(), false);
  assert.equal(await createWeatherCross({ key: 'k', weather: () => shower, fetch: async () => new Response('{}', { status: 403 }) }).turn(), false);
});

test('the server tells the room its own reading, and nothing by itself under test', async t => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-weather-'));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const there = roblox(), real = globalThis.fetch;
  globalThis.fetch = (url, options) => (String(url).startsWith('https://apis.roblox.com/') ? there.fetch(url, options) : real(url, options));
  t.after(() => { globalThis.fetch = real; });
  const app = createRaxServer({ stateDir: dir, guests: true, listHandles: async () => [], robloxKey: 'k' });
  await app.ready;
  app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
  try {
    assert.equal(there.calls.filter(c => c.id === WEATHER_KEY).length, 0, 'under test no line is written by itself');
    const page = await (await real(`http://127.0.0.1:${app.server.address().port}/weather`)).json();
    assert.equal(await app.weatherCross.turn(), true);
    const { shift, at, ...told } = readWeatherLine(there.items[WEATHER_KEY], Date.now());
    const { at: asked, ...held } = page;
    assert.deepEqual(told, held, 'the room is told what a page is');
    assert.equal(shift, zoneSeconds());
  } finally { await app.close(); }
});

test('the room\'s generated files are what weather.mjs makes now', () => {
  for (const [file, make] of Object.entries(FILES))
    assert.equal(readFileSync(title(file), 'utf8'), make(), `${file} is behind rax: node roblox/titles/rax/weather.mjs`);
});

test('the room\'s weatherAt, heading and sky agree with rax\'s', t => {
  let out;
  try { out = execFileSync('luau', [title('tests/weather.luau')], { encoding: 'utf8' }); }
  catch (error) { if (error.code === 'ENOENT') return t.skip('no luau on this machine'); throw error; }
  assert.match(out.trim(), /^\d+ weather checks$/);
});
