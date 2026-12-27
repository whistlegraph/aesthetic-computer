// A body bursts and every sound of its blood is rendered, without a speaker: all the drops, the gush, the bubbles.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { readFile, writeFile } from 'node:fs/promises';
import { createServer } from 'node:http';
import { chromium } from 'playwright';

const root = new URL('../../', import.meta.url);
const server = createServer(async (req, res) => {
  const file = /\.mjs$/.test(req.url) && await readFile(new URL((/^\/[\w-]+\.mjs$/.test(req.url) ? 'rax' : '.') + req.url, root)).catch(() => null);
  res.setHeader('Content-Type', file ? 'application/javascript' : 'text/html');
  res.end(file || '<!doctype html><title>RAX gore</title>');
});
server.listen(0, '127.0.0.1');
await once(server, 'listening');
const browser = await chromium.launch({ headless: true, channel: process.env.RAX_CHROME_CHANNEL });
try {
  const page = await browser.newPage();
  await page.goto('http://127.0.0.1:' + server.address().port);
  const made = await page.evaluate(async () => {
    const { Sfx } = await import('/sfx.mjs'), { Gore, pickGoreSounds } = await import('/gore.mjs');
    const seeded = n => () => (n = (n * 16807) % 2147483647) / 2147483647;
    const render = async (rain, distance) => {
      const seconds = 5, rate = 48000, audio = new OfflineAudioContext(2, seconds * rate, rate), sfx = new Sfx();
      sfx.audio = audio; sfx.output = audio.destination;
      const { SpatialMixer } = await import('/spatial-audio.mjs');
      sfx.spatial = new SpatialMixer(audio); sfx.duckEnvironment = () => {};
      Object.defineProperty(sfx, 'ready', { get: () => true });
      audio.listener.positionX.value = 0; audio.listener.positionY.value = 1.7; audio.listener.positionZ.value = -distance; audio.listener.forwardZ.value = 1;
      const gore = new Gore({ sticky: true, random: seeded(5) }), count = { landed: 0, pop: 0, balloon: 0 }, all = [];
      for (let k = 1; k < seconds * 60 - 2; k++) all.push(audio.suspend(k / 60).then(() => {
        if (k === 12) { gore.gib({ seat: 0, kind: 'blast', fell: 1, impactSpeed: 40, dir: { x: 0, y: 1, z: 0 }, hit: { x: 0, y: .1, z: 0 } }, { x: 0, base: 0, z: 0, yaw: 30 }); sfx[rain ? 'bloodSlam' : 'streetHit']({ x: 0, y: .3, z: 0 }, 40); }
        gore.step(1 / 60, [], 30);
        const drops = gore.takeRain(); count.landed += drops.landed.length;
        if (rain) sfx.bloodRain(drops, 1 / 60);
        for (const e of pickGoreSounds(gore.takeEvents(), 9)) {
          if (e.kind in count) count[e.kind]++;
          ({ burst: () => sfx.gibBurst(e.at, e.size), land: () => sfx.gibLand(e.at, e), bonk: () => sfx.gooBonk(e.at, e), stick: () => sfx.gooStick(e.at, e.size), snap: () => sfx.gooSnap(e.at, e.size),
            spurt: () => sfx.bloodSpurt(e.at, e.size), pop: () => rain && sfx.bloodPop(e.at, e.size), balloon: () => rain && sfx.bloodBalloon(e.at, e.size, e.speed) })[e.kind]?.();
        }
        return audio.resume();
      }));
      const [sound] = await Promise.all([audio.startRendering(), ...all]);
      const L = sound.getChannelData(0), R = sound.getChannelData(1), loud = [];
      let peak = 0;
      for (let s = 0; s < seconds * 4; s++) { let sum = 0; for (let i = s * rate / 4; i < (s + 1) * rate / 4; i++) { sum += L[i] ** 2 + R[i] ** 2; peak = Math.max(peak, Math.abs(L[i]), Math.abs(R[i])); } loud.push(+Math.sqrt(sum / (rate / 2)).toFixed(4)); }
      const wav = new Int16Array(L.length * 2); for (let i = 0; i < L.length; i++) { wav[i * 2] = Math.max(-1, Math.min(1, L[i])) * 32767; wav[i * 2 + 1] = Math.max(-1, Math.min(1, R[i])) * 32767; }
      let text = ''; const bytes = new Uint8Array(wav.buffer); for (let i = 0; i < bytes.length; i += 8192) text += String.fromCharCode(...bytes.subarray(i, i + 8192));
      return { peak, loud, count, gushing: !!sfx.gush, pcm: btoa(text) };
    };
    return { plain: await render(false, 5), full: await render(true, 5), far: await render(true, 40) };
  });
  const sum = m => m.loud.reduce((a, b) => a + b, 0);
  for (const [name, m] of Object.entries(made)) {
    console.log(name, 'peak', m.peak.toFixed(3), JSON.stringify(m.count), 'loudness by quarter second', m.loud.join(' '));
    if (process.env.RAX_CAPTURE) await writeFile(process.env.RAX_CAPTURE + '/gore-' + name + '.pcm', Buffer.from(m.pcm, 'base64'));
  }
  assert.ok(made.full.peak < .9 && made.full.peak > .02, 'neither clipped nor lost');
  assert.ok(made.full.count.landed > 200 && made.full.count.pop > 8);
  assert.ok(sum(made.full) > sum(made.plain) * 1.1, 'the blood is heard over the body');
  assert.ok(Math.max(...made.full.loud) === Math.max(...made.full.loud.slice(0, 4)), 'the blow is the loudest of it');
  assert.ok(sum(made.far) < sum(made.full) * .5, 'and is quieter far off');
  console.log('Gore sound passed');
} finally { await browser.close(); server.close(); }
