// Compare the full CPU screen and the shipping WebGPU path in isolated pages.
// The two interpreters receive identical clock values and random draws.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-roz-'));
const app = createRaxServer({ stateDir, prefix: '/rax', guests: false, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port + '/rax/';
  browser = await chromium.launch({
    channel: 'chrome', headless: false,
    args: process.platform === 'linux' ? [
      '--enable-unsafe-webgpu', '--enable-gpu', '--ignore-gpu-blocklist', '--ozone-platform=x11',
      '--enable-features=Vulkan', '--use-vulkan=native', '--use-angle=vulkan',
    ] : [],
  });
  const errors = [];
  async function run(gpu) {
    const page = await browser.newPage();
    page.on('pageerror', e => errors.push(e.message));
    await page.route('**/*', route => {
      const url = route.request().url();
      if (!url.startsWith(base)) return route.abort();
      if (new URL(url).pathname === '/rax/client.mjs') return route.fulfill({ contentType: 'text/javascript', body: '' });
      return route.continue();
    });
    try {
      await page.goto(base);
      return await page.evaluate(async gpu => {
        const { createTextures, keyOf } = await import('./textures.mjs');
        const { loaders } = await import('./texture-loaders.mjs');
        const { VIDEOTRAMP } = await import('./trampoline-props.mjs');
        const side = 128, size = side * side * 4, frames = 600;
        const result = new Uint8Array(size * frames);
        const host = {
          texture(layer, picture) { this.latest = picture.pixels; return size; },
          textureScale(layer, w, h) { if (layer !== 0 || w !== side || h !== side) throw Error('Invalid layer scale'); },
        };
        let read;
        if (gpu) {
          const adapter = await navigator.gpu.requestAdapter();
          if (!adapter || adapter.info?.isFallbackAdapter) throw Error('Hardware WebGPU required');
          const device = host.device = await adapter.requestDevice();
          host.pictures = device.createTexture({
            size: [256,256,2], format: 'rgba8unorm',
            usage: GPUTextureUsage.RENDER_ATTACHMENT | GPUTextureUsage.COPY_SRC | GPUTextureUsage.TEXTURE_BINDING,
          });
          read = device.createBuffer({ size, usage: GPUBufferUsage.COPY_DST | GPUBufferUsage.MAP_READ });
        }
        const textures = createTextures({ host, loaders, now: () => 0 });
        const key = keyOf(VIDEOTRAMP);
        const source = () => textures.sources()[0];
        const RealDate = Date;
        let time = 10000, seed = 37;
        window.Date = class extends RealDate {
          constructor(...args) { super(...(args.length ? args : [Date.now()])); }
          static now() { return 1700000000000 + time; }
        };
        performance.now = () => time;
        Math.random = () => ((seed = (Math.imul(seed, 1664525) + 1013904223) >>> 0) / 4294967296);
        textures.resolve(key);
        for (let i = 0; source().state === 'loading' && i < 1500; i++) await new Promise(r => setTimeout(r, 10));
        if (source().state !== 'ready' || (source().backend === 'webgpu') !== gpu) throw Error('Unexpected backend ' + JSON.stringify(source()));
        seed = 42;
        for (let i = 0; i < frames; i++) {
          time += 50;
          textures.resolve(key);
          textures.tick(time);
          if (source().frames !== i + 1) throw Error('Missed step ' + i);
          if (!gpu) result.set(host.latest, i * size);
          else {
            if (host.latest) throw Error('Unexpected CPU fallback at ' + i);
            const encoder = host.device.createCommandEncoder();
            encoder.copyTextureToBuffer({ texture: host.pictures }, { buffer: read, bytesPerRow: side * 4 }, [side,side,1]);
            host.device.queue.submit([encoder.finish()]);
            await read.mapAsync(GPUMapMode.READ);
            result.set(new Uint8Array(read.getMappedRange()), i * size);
            read.unmap();
          }
        }
        if (gpu) {
          // A genuine validation failure has to hand the next tick to the CPU.
          host.pictures.destroy();
          for (let i = 0; i < 6 && !host.latest; i++) {
            textures.resolve(key); textures.tick(time += 50);
            await host.device.queue.onSubmittedWorkDone();
            await new Promise(r => setTimeout(r, 20));
          }
          if (!host.latest || source().backend === 'webgpu') throw Error('Missing fallback after failed GPU submission');
        }
        textures.destroy();
        host.device?.destroy();
        const sums = [];
        for (let i = 0; i < frames; i++) {
          const hash = await crypto.subtle.digest('SHA-256', result.subarray(i * size, (i + 1) * size));
          sums.push(Array.from(new Uint8Array(hash), b => b.toString(16).padStart(2, '0')).join(''));
        }
        return sums;
      }, gpu);
    } finally { await page.close(); }
  }
  const cpu = await run(false), gpu = await run(true);
  assert.equal(cpu.length, 600);
  assert.ok(new Set(cpu).size > 580);
  for (const [frame, digest] of cpu.entries()) assert.equal(gpu[frame], digest, 'Different pixels at frame ' + frame);
  assert.deepEqual(errors, []);
  console.log('600 seeded KidLisp screen and WebGPU texture digests match. GPU validation failure returned to CPU.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
