// Feed scheduled AudioBuffers through the real receiver graph without contacting a station.
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import { chromium } from 'playwright';

const browser = await chromium.launch({ channel: 'chrome', args: ['--autoplay-policy=no-user-gesture-required'] });
try {
  const page = await browser.newPage();
  await page.route('http://localhost:7777/**', async route => {
    const path = new URL(route.request().url()).pathname;
    if (path === '/') return route.fulfill({ contentType: 'text/html', body: '<title>radio test</title>' });
    if (path === '/sfx.mjs') return route.fulfill({ contentType: 'text/javascript', body: await readFile(new URL('../sfx.mjs', import.meta.url), 'utf8') });
    if (path === '/radio-stream.mjs') return route.fulfill({ contentType: 'text/javascript', body: 'export const mixTimedMP3 = (...args) => window.broadcast(...args)' });
    return route.fulfill({ status: 404 });
  });
  await page.goto('http://localhost:7777/');
  const result = await page.evaluate(async () => {
    const { Sfx, radioPreview } = await import('/sfx.mjs');
    const mix = new Sfx();
    const audio = mix.audio = new AudioContext();
    await audio.resume();
    mix.monitor = audio.createGain();
    mix.monitor.gain.value = 0;
    mix.monitor.connect(audio.destination);
    const selected = { id: 'a', url: 'left' }, tower = { id: 'b', url: 'right' };
    window.broadcast = (a, url, abort, play) => {
      const buffer = a.createBuffer(url === 'mono' ? 1 : 2, a.sampleRate * 4, a.sampleRate);
      const signal = buffer.getChannelData(url === 'right' ? 1 : 0);
      for (let i = 0; i < signal.length; i++) signal[i] = Math.sin(i * .045) * .6;
      play(buffer, 0, buffer.duration, Date.now() + 40);
    };
    const at = { x: 0, y: 1, z: -1 };
    mix.roomRadio('wrist', at, selected, 1);
    mix.roomRadio('tower', at, tower, 1);
    const wait = ms => new Promise(done => setTimeout(done, ms));
    for (let i = 0; i < 100 && !mix.radios.get('wrist')?.playing; i++) await wait(20);
    const read = (selectedStation, t) => mix.radioWave(radioPreview(mix.radios, selectedStation, tower), t, 10);
    read(selected, 0); read(null, 0);
    await wait(240);
    const wrist = read(selected, 240), roof = read(null, 240);
    const channels = scope => scope?.channels.map(samples => Math.max(...samples));
    const wristPeaks = channels(wrist), towerPeaks = channels(roof);
    read(selected, 300);
    const throttled = wrist?.at === 240;
    const tuning = read({ id: 'c' }, 400) === null;
    for (const source of mix.radios.get('wrist').sources) source.stop();
    await wait(120);
    const gap = read(selected, 450) === null;
    mix.roomRadio('wrist', at, selected, 0);
    const muted = read(selected, 500) === null;
    mix.stopRadio('wrist');
    const stopped = read(selected, 600) === null;
    const mono = { id: 'c', url: 'mono' };
    mix.roomRadio('wrist', at, mono);
    await wait(120);
    read(mono, 700);
    await wait(120);
    const monoPeaks = channels(read(mono, 850));
    mix.stopRadio('tower'); mix.stopRadio('wrist');
    await audio.close();
    return { wristPeaks, towerPeaks, monoPeaks, throttled, tuning, muted, stopped, gap };
  });
  assert.deepEqual(result.wristPeaks, [15, 0]);
  assert.deepEqual(result.towerPeaks, [0, 15]);
  assert.deepEqual(result.monoPeaks, [15, 15]);
  for (const key of ['throttled', 'tuning', 'muted', 'stopped', 'gap']) assert.equal(result[key], true, key);
  console.log('Scheduled stereo radio passes independent wrist/tower channels, mute, switching and the FF1 sampling limit.');
} finally { await browser.close(); }
