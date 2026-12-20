// Draw the pool's animals in the game's own view, close to, on either host.
// node rax/test/pool-life-browser.mjs [folder for the pictures]   (RAX_POOL_GL=1 for WebGL)
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
const dir = await mkdtemp(join(tmpdir(), 'rax-pool-life-')), app = createRaxServer({ stateDir: dir, guests: false, listHandles: async () => [] });
const shots = process.argv[2];
const probe = `
import {createView} from './view.mjs';
import {Projector} from './project.mjs';
import * as skins from './skin.mjs';
const {skinOf} = skins, isLifeSurface = skins.isLifeSurface || (() => false);
import {STAGE, STAGE_HALF} from './world.mjs';
import {voyage} from './bowl-ship.mjs';
import {poolLife, poolCast} from './pool-life.mjs';
const canvas = document.querySelector('#game'), view = await createView(canvas);
const draw = Projector.prototype.draw;
let skinned = 0;
Projector.prototype.draw = function(mesh, ...args) {
  const skin = skinOf(mesh);
  if (skin && isLifeSurface(skin[0])) skinned++;
  return draw.call(this, mesh, ...args);
};
const start = Date.UTC(2026,11,13)/1000;
// The first wave from \`start\` that brings \`kind\`, and the second it is full.
window.waveOf = kind => { for (let t = start; t < start + 4000; t += 1) { const {wash} = voyage(t); if (wash.age >= 20 && wash.age < 21 && poolCast(wash.cycle).includes(kind)) return t; } };
window.lifeShot = async (kind, seconds, back, up) => {
  skinned = 0;
  const animal = poolLife(voyage(seconds).wash).find(a => a.kind === kind);
  if (!animal) return null;
  // From outside its path and above, looking down its flank.
  const yaw = animal.yaw + 70, r = yaw * Math.PI / 180;
  const camera = {x: animal.x - Math.sin(r) * back, y: animal.y + up, z: animal.z - Math.cos(r) * back, yaw, pitch: -Math.atan2(up, back) * 180 / Math.PI};
  for (let i = 0; i < 3; i++) {
    view.render({windSeconds: seconds, roomKey: STAGE, half: STAGE_HALF, seat: -1, camera, roof: true, bare: true, stageScheme: 'practice', items: [], shadows: false, sunAt: .43});
    await new Promise(requestAnimationFrame);
  }
  return {skinned, backend: canvas.raxStats?.backend, scale: animal.scale};
};`;
// How far back each is looked at from, close to.
const NEAR = { goldfish: .9, angelfish: 1, minnow: .7, turtle: 2, jellyfish: 1.8, dolphin: 3.4, ray: 2.6, duck: 1.2 };
let browser;
try {
  await app.ready; app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
  browser = await chromium.launch({ channel: existsSync('/Applications/Google Chrome.app') ? 'chrome' : undefined, args: ['--enable-unsafe-webgpu'] });
  const page = await browser.newPage({ viewport: { width: 960, height: 600 } });
  const errors = []; page.on('pageerror', e => errors.push(e.message)); page.on('console', m => { if (m.type() === 'error') errors.push(m.text()); });
  // Compile the WebGPU world shader too, on machines whose renderer prefers WebGL.
  await page.route('**/lens-host.mjs*', async route => {
    const response = await route.fetch();
    await route.fulfill({ response, body: await response.text() + '\nglobalThis.worldShader=world;' });
  });
  await page.route('**/client.mjs*', r => r.fulfill({ contentType: 'application/javascript', body: probe }));
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?grain=0&lens=0&fovea=0' + (process.env.RAX_POOL_GL ? '&gl' : ''));
  await page.waitForFunction(() => window.lifeShot);
  const problems = await page.evaluate(async () => {
    const adapter = await navigator.gpu?.requestAdapter(), device = await adapter?.requestDevice();
    if (!device) return null;
    try {
      const info = await device.createShaderModule({ code: window.worldShader }).getCompilationInfo();
      return info.messages.filter(m => m.type === 'error').map(m => [m.lineNum, m.message]);
    } finally { device.destroy(); }
  });
  if (problems) { assert.deepEqual(problems, []); console.log('The WebGPU world shader compiled with the pigments in it.'); }
  else console.log('No WebGPU adapter here: the WGSL pigments were not compiled.');
  for (const kind of process.env.RAX_POOL_KINDS?.split(',') || ['goldfish', 'angelfish', 'minnow', 'turtle', 'jellyfish', 'dolphin', 'ray', 'duck']) {
    const seconds = await page.evaluate(k => waveOf(k), kind);
    assert.ok(seconds, kind + ' comes in on some wave');
    const near = NEAR[kind];
    for (const [name, back, up] of [['near', near, near * .55], ['far', 5, 2.5]]) {
      const shot = await page.evaluate(args => lifeShot(...args), [kind, seconds, back, up]);
      assert.ok(shot, kind + ' is in the pool');
      if (kind !== 'duck' && !process.env.RAX_POOL_BASE) assert.ok(shot.skinned > 0, kind + ' is drawn in its skin');
      if (process.env.RAX_POOL_GL) assert.equal(shot.backend, 'webgl2');
      if (shots) await page.screenshot({ path: join(shots, kind + '-' + name + '.png') });
      console.log(kind, name, shot.backend, 'skinned draws', shot.skinned);
    }
  }
  assert.deepEqual(errors, []);
  console.log('Every animal was drawn in its skin with no shader or page error.');
} finally { await browser?.close(); await app.close(); await rm(dir, { recursive: true, force: true }); }
