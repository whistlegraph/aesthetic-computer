#!/usr/bin/env node
// Render a recorded take locally, sampling the recorded clock once per output frame.
import { chromium } from 'playwright';
import { execFile } from 'node:child_process';
import { parseArgs, promisify } from 'node:util';
import { readFile, writeFile, mkdtemp, rm, link } from 'node:fs/promises';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const { values, positionals } = parseArgs({
  allowPositionals: true,
  options: {
    size: { type: 'string' },
    fps: { type: 'string', default: '24' },
    start: { type: 'string', default: '0' },
    duration: { type: 'string' },
  },
});
if (positionals.length !== 2)
  throw Error(
    'Usage: node rax/export/webgpu.mjs take.raxrec output.mp4 [--size 720x1280] [--fps 24] [--start seconds] [--duration seconds]',
  );
const [take, output] = positionals.map((p) => resolve(p));
const meta = JSON.parse(await readFile(join(take, 'meta.json'), 'utf8'));
const frames = (await readFile(join(take, 'frames.jsonl'), 'utf8'))
  .trim()
  .split('\n')
  .map((line) => JSON.parse(line));
// The recorder writes each line after its new meshes finish saving.
frames.sort((a, b) => a.n - b.n);
if (!frames.length || !frames.every((f, i) => Number.isFinite(f.t) && (!i || f.t >= frames[i - 1].t)))
  throw Error('Invalid recording clock');
const size = values.size ?? meta.size.join('x');
if (!/^\d+x\d+$/.test(size)) throw Error('Expected a size such as 720x1280');
const [width, height] = size.split('x').map(Number);
const fps = Number(values.fps),
  start = Number(values.start);
const length = (frames.at(-1).t - frames[0].t) / 1000 + 1 / fps;
const duration = values.duration === undefined ? length - start : Number(values.duration);
if (
  ![width, height].every((n) => Number.isInteger(n) && n > 0 && n <= 8192 && n % 2 === 0) ||
  !(fps > 0 && fps <= 120 && start >= 0 && duration > 0 && start + duration <= length + 0.000001)
)
  throw Error('Invalid size, frame rate or time range');
const origin = 'http://127.0.0.1';
const rax = fileURLToPath(new URL('../', import.meta.url));
const modules = new Map();
for (const name of [
  'project',
  'planet',
  'skin',
  'lens-host',
  'sky-dome',
  'sky',
  'paint',
  'chunky-font',
  'solids',
])
  modules.set('/' + name + '.mjs', join(rax, name + '.mjs'));
for (const name of ['scene3d', 'scene3d-webgpu', 'block-font'])
  modules.set('/engine/' + name + '.mjs', join(rax, '../xbox/live/', name + '.mjs'));
// Match the game server's route for the shared font.
modules.set('/handle-font.mjs', join(rax, '../system/public/aesthetic.computer/lib/pixel-font-data.mjs'));
const dir = await mkdtemp(join(dirname(output), '.rax-webgpu-'));
let browser;
try {
  const args = ['--enable-unsafe-webgpu'];
  if (process.platform === 'linux')
    args.push('--enable-gpu', '--enable-features=Vulkan', '--use-vulkan=native', '--use-angle=vulkan');
  browser = await chromium.launch({ channel: 'chrome', headless: false, args });
  const page = await browser.newPage({ viewport: { width, height }, serviceWorkers: 'block' });
  await page.route('**/*', async (route) => {
    const url = new URL(route.request().url());
    if (url.origin !== origin) return route.abort();
    if (url.pathname === '/')
      return route.fulfill({ contentType: 'text/html', body: '<!doctype html><canvas></canvas>' });
    const path = modules.get(url.pathname);
    if (!path) return route.fulfill({ status: 404, body: 'Unknown module' });
    return route.fulfill({ path, contentType: 'text/javascript' });
  });
  await page.goto(origin);
  const gpu = await page.evaluate(
    async ({ width, height, sourceAspect }) => {
      const { Projector } = await import('/project.mjs');
      const { LensScene3D } = await import('/lens-host.mjs');
      const { lensWide } = await import('/planet.mjs');
      const { skyDome } = await import('/sky-dome.mjs');
      const { stepOf } = await import('/sky.mjs');
      const adapter = await navigator.gpu?.requestAdapter({ powerPreference: 'high-performance' });
      if (!adapter || adapter.info.isFallbackAdapter) throw Error('Hardware WebGPU adapter unavailable');
      const device = await adapter.requestDevice();
      const canvas = document.querySelector('canvas');
      canvas.width = width;
      canvas.height = height;
      const host = new LensScene3D(canvas, device, { maxTriangles: 98304 });
      await host.ready;
      const p = new Projector(host.scene),
        meshes = new Map();
      let failure;
      device.addEventListener('uncapturederror', (e) => {
        failure = e.error.message;
      });
      device.lost.then((info) => {
        failure = info.message || 'GPU device lost';
      });
      window.drawRecord = ({ frame, fresh }) => {
        if (failure) throw Error(failure);
        for (const [id, data] of fresh) {
          const bytes = Uint8Array.from(atob(data), (c) => c.charCodeAt(0));
          meshes.set(id, new Float32Array(bytes.buffer));
        }
        const { eye, forward: f, up: u, sy, lens } = frame.camera;
        p.eye = eye;
        p.forward = f;
        p.up = u;
        p.right = [f[1] * u[2] - f[2] * u[1], f[2] * u[0] - f[0] * u[2], f[0] * u[1] - f[1] * u[0]];
        p.sy = sy;
        p.sx = (frame.camera.sx * sourceAspect * height) / width;
        p.lens = lens ?? 0;
        p.card = true;
        p.stretch = lensWide(p.sx, p.sy, p.lens);
        p.planet = frame.planet;
        p.ground = frame.ground;
        host.scene.beginFrame();
        p.frame();
        p.bends = false;
        p.replaySky(skyDome(stepOf(frame.sky.phase)));
        p.bends = true;
        for (const [id, ...pose] of frame.draws) p.draw(meshes.get(id), ...pose);
        host.present({ lens: { sx: p.sx, sy: p.sy, lens: p.lens, wide: p.stretch, over: 1, aa: 1 } });
        return canvas.toDataURL('image/png').split(',')[1];
      };
      return [adapter.info.vendor, adapter.info.architecture, adapter.info.description]
        .filter(Boolean)
        .join(' ');
    },
    { width, height, sourceAspect: meta.size[0] / meta.size[1] },
  );
  const count = Math.ceil(duration * fps - 1e-8);
  console.log(`WebGPU ${gpu} | ${width}x${height} | ${count} frames @ ${fps} fps`);
  const loaded = new Set();
  let cursor = 0;
  for (let i = 0; i < count; i++) {
    const t = frames[0].t + (start + i / fps) * 1000;
    while (cursor + 1 < frames.length && frames[cursor + 1].t <= t) cursor++;
    const frame = frames[cursor],
      fresh = [];
    for (const [id] of frame.draws) {
      if (loaded.has(id)) continue;
      if (!Number.isSafeInteger(id) || id < 0) throw Error('Invalid mesh ID');
      const bytes = await readFile(join(take, 'meshes', id + '.bin'));
      if (bytes.length % 72) throw Error('Invalid triangle data for mesh ' + id);
      fresh.push([id, bytes.toString('base64')]);
      loaded.add(id);
    }
    const png = await page.evaluate((payload) => window.drawRecord(payload), { frame, fresh });
    await writeFile(join(dir, String(i).padStart(6, '0') + '.png'), Buffer.from(png, 'base64'));
  }
  await promisify(execFile)('ffmpeg', [
    '-v',
    'error',
    '-framerate',
    String(fps),
    '-i',
    join(dir, '%06d.png'),
    '-c:v',
    'libx264',
    '-pix_fmt',
    'yuv420p',
    '-crf',
    '17',
    '-movflags',
    '+faststart',
    join(dir, 'movie.mp4'),
  ]);
  await link(join(dir, 'movie.mp4'), output);
  console.log(output);
} finally {
  await browser?.close();
  await rm(dir, { recursive: true, force: true });
}
