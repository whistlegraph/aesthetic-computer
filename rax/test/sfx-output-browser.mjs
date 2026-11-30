// Render the actual PannerNode and production master DSP without using a speaker.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { readFile } from 'node:fs/promises';
import { createServer } from 'node:http';
import { chromium, webkit } from 'playwright';

const dir = new URL('../', import.meta.url);
const server = createServer(async (req, res) => {
  if (['/sfx.mjs', '/smash-sfx.mjs', '/smash.mjs'].includes(req.url)) {
    res.setHeader('Content-Type', 'application/javascript');
    res.end(await readFile(new URL(req.url.slice(1), dir)));
  } else res.end('<!doctype html><title>RAX audio</title>');
});
server.listen(0, '127.0.0.1');
await once(server, 'listening');
let browser;
try {
  browser = process.env.RAX_WEBKIT === '1' ? await webkit.launch() :
    await chromium.launch({ headless: true, ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}) });
  const page = await browser.newPage();
  await page.goto('http://127.0.0.1:' + server.address().port);
  for (const fallback of [false, true]) {
    const result = await page.evaluate(async (fallback) => {
      const { Sfx, SpatialTones } = await import('/sfx.mjs');
      await import('/smash-sfx.mjs');
      const rate = 48000, audio = new OfflineAudioContext(2, rate, rate);
      if (fallback) Object.defineProperty(audio, 'audioWorklet', { value: null });
      window.AudioContext = function () { return audio; };
      const sfx = new Sfx();
      sfx.heal = sfx.loadScream = () => {};
      Object.defineProperty(sfx, 'ready', { get: () => true });
      await sfx.wake();
      await sfx.protected;
      sfx.frame();
      const listener = { x: 0, y: 0, z: 0, fx: 0, fy: 1, fz: 0 }, tones = new SpatialTones(sfx);
      const tone = (x, id) => ({ key: id, wave: 'triangle', x, y: 0, z: 0, gain: () => 1, frequency: () => 330 });
      tones.update([tone(0, 'center'), tone(-2, 'left')], listener, 0);
      const nearModel = tones.voices.get('center').pan.panningModel, farModel = tones.voices.get('left').pan.panningModel;
      const at = { x: -1.5, y: 0, z: 1 };
      // Competing full-scale combat events over sustained positional audio.
      for (let i = 0; i < 36; i++) { sfx.shot(null, true, at); sfx.gibBurst(at); }
      // Keep driving both ears past full scale until well after the simulated frames stop.
      const loud = audio.createOscillator(), gain = audio.createGain();
      gain.gain.value = 12; loud.connect(gain).connect(sfx.output); loud.start(0.1);
      const rendered = await audio.startRendering();
      let peak = 0, tail = 0, stereo = 0;
      const l = rendered.getChannelData(0), r = rendered.getChannelData(1);
      for (let i = 0; i < l.length; i++) {
        const sample = Math.max(Math.abs(l[i]), Math.abs(r[i]));
        peak = Math.max(peak, sample);
        if (i > rate * 0.70) tail = Math.max(tail, sample);
        if (i < rate * 0.1) stereo += Math.abs(l[i] - r[i]);
      }
      return { path: sfx.limiter?.constructor.name, peak, tail, stereo, nearModel, farModel };
    }, fallback);
    console.log(result);
    assert.equal(result.path, fallback ? 'ScriptProcessorNode' : 'AudioWorkletNode');
    assert.equal(result.nearModel, 'equalpower');
    assert.equal(result.farModel, 'HRTF');
    assert.ok(result.peak > 0.75 && result.peak <= Math.fround(0.8));
    assert.ok(result.stereo > 0.1);
    assert.equal(result.tail, 0);
  }
} finally { await browser?.close(); server.close(); }
