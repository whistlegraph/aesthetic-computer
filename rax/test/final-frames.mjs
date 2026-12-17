// node rax/test/final-frames.mjs --frames 120 --out tmp/rax/frames
// Capture Chrome's composited picture, including the lens, glass and HUD.
// --against compares with an earlier run made at the same resolution.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, readFile, realpath, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { parseArgs } from 'node:util';
import { launchChrome, importMap } from './render-fixture.mjs';
import { compareFrames, writeFrameViewer } from './frame-viewer.mjs';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const {values} = parseArgs({options: {
  frames: {type: 'string', default: '0'},
  out: {type: 'string'},
  against: {type: 'string'},
  ff1: {type: 'boolean', default: false},
}});
values.out ??= values.ff1 ? 'tmp/rax/frames-ff1' : 'tmp/rax/frames';
const frames = Number(values.frames);
assert(Number.isSafeInteger(frames) && frames >= 0, 'Use a whole number of frames');
await mkdir(values.out, {recursive: true});
if (values.against) assert.notEqual(await realpath(values.out), await realpath(values.against),
  'Use different directories for the reference and new frames');
const viewport = values.ff1 ? {width: 1280, height: 720} : {width: 960, height: 540};
const backends = ['webgpu', 'webgl2', 'canvas2d'];
const scenes = [
  {name: 'bank', age: 95, count: 1, z: -3.6, pitch: -5},
  {name: 'glass', age: 123, count: 4, z: 8, pitch: 0},
  {name: 'wave', age: 9.4, count: 4, z: -3, pitch: 3},
  {name: 'pool', age: 22, count: 8, z: -6, pitch: -8, third: true},
];
const fixture = `<!doctype html><style>
body{margin:0;overflow:hidden}canvas{display:block;width:100vw;height:100vh;image-rendering:pixelated}
canvas[data-rax-display]{position:absolute;inset:0;pointer-events:none}html.rax-camera-one #game{position:relative}
</style><canvas id="game"></canvas>
${importMap}`;

async function prepare({name, age, count, z, pitch, third}) {
  const {createView} = await import('./view.mjs');
  const {spawn, STAGE, STAGE_HALF, CFG} = await import('./world.mjs');
  const {bowlLevel} = await import('./bowl-ship.mjs');
  const view = await createView(document.querySelector('#game'));
  const {canvas} = view;
  const members = Array.from({length: count}, (_, seat) => ({seat, handle: 'skater' + seat}));
  const level = bowlLevel(age);
  const players = members.map(({seat: i}) => ({
    ...spawn(i), seat: i, alive: true, wrist: true, skyEntry: false,
    x: i ? (i % 2 ? 1 : -1) * (1.2 + i % 3) : 0,
    y: level ? level + .48 : CFG.eyeHeight, z: i ? 6 - Math.floor(i / 2) * 2.4 : z,
    yaw: i ? 160 : 0, pitch: i ? 0 : pitch, swimming: !!level, onGround: !level, vx: 0, vy: 0, vz: 0,
  }));
  const state = {
    roomKey: STAGE, half: STAGE_HALF, roof: true, third, players, members, me: players[0], seat: 0,
    items: [], input: 'pad', shadows: true, sunAt: name === 'pool' ? .02 : .42,
    radio: {delay: .08, uneven: .16},
  };
  const epoch = Date.UTC(2026, 11, 13) / 1000;
  const now = performance.now;
  window.draw = (sample, freeze) => {
    const seconds = sample / 60;
    state.frameAt = 5000 + seconds * 1000;
    state.worldTime = 12 + seconds;
    state.windSeconds = epoch + age + seconds;
    // Give particles and pose updates the same start time on each backend.
    // During timing, let the clock advance inside the draw for CPU stats.
    const start = now.call(performance);
    performance.now = freeze ? () => state.frameAt : () => state.frameAt + (now.call(performance) - start);
    try { view.render(state); } finally { performance.now = now; }
    return canvas.raxStats;
  };
  // Let textures settle and the wrist camera finish lifting into third
  // person (1.65 seconds). The captured HUD uses the same 60 Hz clock.
  for (let i = third ? -120 : -15; i <= 0; i++) {
    await new Promise(requestAnimationFrame);
    window.draw(i, true);
  }
  const s = canvas.raxStats;
  return {backend: s.backend, width: canvas.width, height: canvas.height,
    sharedDisplay: !!document.querySelector('canvas[data-rax-display]'),
    triangles: s.triangles, mirror: s.glass?.triangles, mirrorResident: s.glass?.residentFaces,
    quality: s.qualityLevel};
}

async function measure(frames) {
  const cpu = [], intervals = [], world = [], present = [];
  let previous = await new Promise(requestAnimationFrame);
  for (let i = -30; i < frames; i++) {
    const s = window.draw(i + 31, false);
    const now = await new Promise(requestAnimationFrame);
    if (i >= 0) {
      intervals.push(now - previous);
      cpu.push(s.cpuMs);
      world.push(s.sectionMs[0]);
      present.push(s.presentMs);
    }
    previous = now;
  }
  const stats = a => {
    a.sort((x, y) => x - y);
    const at = q => +a[Math.floor(q * (a.length - 1))].toFixed(2);
    return {p50: at(.5), p95: at(.95)};
  };
  return {fps: +(1000 * frames / intervals.reduce((a,b) => a + b, 0)).toFixed(1),
    intervalMs: stats(intervals), cpuMs: stats(cpu), worldMs: stats(world), presentMs: stats(present)};
}

const app = createRaxServer({guests: true, prefix: '/rax'});
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const base = 'http://127.0.0.1:' + app.server.address().port + '/rax/';
const url = base + 'final-frames' + (values.ff1 ? '?console=ff1' : '');
let browser;
const errors = [];
async function createPage(backend) {
  const page = await browser.newPage({viewport, deviceScaleFactor: 1, timezoneId: 'UTC'});
  page.on('pageerror', error => errors.push(error.message));
  page.on('console', m => {
    if (m.type() === 'error' || /validation error|INVALID_OPERATION/i.test(m.text())) errors.push(m.text());
  });
  await page.addInitScript(backend => {
    if (location.protocol === 'about:') return;
    (new URLSearchParams(location.search).get('console') === 'ff1' ? localStorage : sessionStorage).setItem('ac-density', '2');
    // Playwright's virtual clock also schedules animation frames. Keep
    // the browser's own frame callbacks and high resolution timer.
    const fixed = Date.UTC(2026, 11, 13, 0, 1, 40);
    window.Date = class extends Date {
      constructor(...args) { super(...(args.length ? args : [fixed])); }
      static now() { return fixed; }
    };
    let seed = 71;
    Math.random = () => ((seed = (Math.imul(1664525, seed) + 1013904223) >>> 0) / 4294967296);
    if (backend !== 'webgpu') Object.defineProperty(navigator, 'gpu', {value: undefined});
    if (backend === 'canvas2d') {
      const get = HTMLCanvasElement.prototype.getContext;
      HTMLCanvasElement.prototype.getContext = function (kind, ...args) {
        return kind === 'webgl2' ? null : get.call(this, kind, ...args);
      };
    }
  }, backend);
  // Use the seeded night sky. A live MIME catalogue can arrive between
  // the two screenshots and replace the placeholder stars mid-run.
  await page.route(/\/api\/mime\?sky=/, r => r.fulfill({
    json: {stars: []}, headers: {'access-control-allow-origin': '*'},
  }));
  await page.route('**/favicon.ico', r => r.fulfill({status: 204}));
  await page.route(url, r => r.fulfill({contentType: 'text/html', body: fixture}));
  return page;
}

try {
  // Reuse one tab per renderer. Closing individual tabs can terminate
  // headless macOS Chrome on a worker with no display attached.
  const pages = {};

  browser = await launchChrome();
  const report = {viewport, frames, scenes, ff1: values.ff1, chrome: browser.version(), results: {}, differences: {}};
  for (const scene of scenes) {
    const images = {};
    const results = report.results[scene.name] = {};
    const diffs = report.differences[scene.name] = {};
    for (const backend of backends) {
      const page = pages[backend] ??= await createPage(backend);
      await page.bringToFront();
      await page.goto(url);
      const info = results[backend] = await page.evaluate(prepare, scene);
      assert.equal(info.backend, backend);
      assert.equal(info.sharedDisplay, values.ff1 && backend === 'webgpu');
      assert.equal(info.quality, 0);
      if (backend !== 'canvas2d')
        assert(info.mirror > 0 || info.mirrorResident > 0, scene.name + ' has no reflection');
      // The software path limits the TV grid to 480 columns and uses whole CSS pixels.
      const scale = values.ff1 && backend === 'canvas2d' ? 3 : 2;
      assert.deepEqual([info.width, info.height], [Math.ceil(viewport.width / scale), viewport.height / scale]);
      const file = scene.name + '-' + backend + '.png';
      const image = images[backend] = PNG.sync.read(await page.screenshot({path: join(values.out, file)}));
      assert(new Set(new Uint32Array(image.data.buffer, image.data.byteOffset, image.width * image.height)).size > 64, file + ' is blank');
      for (const other of Object.keys(images)) {
        if (other !== backend) diffs[other + '-' + backend] = compareFrames(images[other], image);
      }
      if (values.against) diffs[backend] = compareFrames(PNG.sync.read(await readFile(join(values.against, file))), image);
      if (frames) info.timing = await page.evaluate(measure, frames);
      console.log(scene.name, backend, JSON.stringify(info));
      await page.goto('about:blank'); // Free the scene and its GPU context between samples.
    }
    console.log(scene.name, JSON.stringify(diffs));
  }
  assert.deepEqual([...new Set(errors)], []);
  await writeFile(join(values.out, 'frames.json'), JSON.stringify(report, null, 2) + '\n');
  await writeFrameViewer(values.out, values.against, report, [
    values.ff1 && 'Local FF1 layout.',
    frames && frames + ' timed frames per scene after 30 warmup frames.',
  ].filter(Boolean).join(' '));
  console.log(join(values.out, 'index.html'));
} finally {
  await browser?.close();
  await app.close();
}
