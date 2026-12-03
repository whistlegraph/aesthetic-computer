// Verify the archive sent by the real game, with a local room and mocked upload.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-transfer-'));
const server = createRaxServer({ stateDir: dir, guests: true, verifyIdentity: async () => ({ handle: 'tester', sub: 'account:tester' }) });
await server.ready;
server.server.listen(0, '127.0.0.1');
await once(server.server, 'listening');
const browser = await chromium.launch({ headless: true, channel: 'chrome', args: ['--enable-unsafe-webgpu'] });
try {
  const page = await browser.newPage({ viewport: { width: 560, height: 360 } });
  const errors = [];
  page.on('pageerror', e => { errors.push(e.message); console.error(e.message); });
  page.on('console', m => { if (m.text().includes('replay upload')) console.error(m.text()); });
  await page.addInitScript(() => {
    const Socket = window.WebSocket;
    window.WebSocket = class extends Socket {
      constructor(...args) { super(...args); if (!window.testSocket) window.testSocket = this; }
    };
    window.acTOKEN = 'tester';
    localStorage.setItem('rax-stats', '1');
  });
  let archive;
  await page.route('**/presigned-upload-url/zip/**', r => r.fulfill({ json: { uploadURL: 'https://aesthetic.computer/test.zip', slug: 'tester/test.zip' } }));
  await page.route('**/test.zip', r => { archive = r.request().postDataBuffer(); return r.fulfill({ body: '' }); });
  await page.route('**/api/track-tape', r => r.fulfill({ json: { code: 'test' } }));
  await page.goto('http://127.0.0.1:' + server.server.address().port + '/?room=tape-test&debug');
  await page.waitForFunction(() => window.raxDebug?.().player);
  const seat = await page.evaluate(() => raxDebug().seat);
  const room = server.rooms.get('tape-test'), match = room.match;
  await page.locator('#game').click();
  const gun = { id: 'test-gun', kind: 'shoot', holder: seat, x: 0, y: 1, z: 0, ammo: 10, auto: true, cool: [] };
  match.items.set(gun.id, gun);
  // Another target in range takes the safety off in this room.
  match.drones.push({ id: 81, x: 9, y: 1, dir: 1, alive: true });
  await delay(450);
  await page.keyboard.press('g');
  assert.equal(await page.evaluate(() => !!document.querySelector('#game').raxStats.promptOpen), false);
  await page.keyboard.down('Enter');
  for (let i = 0; i < 30 && gun.ammo > 8; i++) await delay(50);
  await page.keyboard.up('Enter');
  assert.ok(gun.ammo <= 8, 'Enter fires the equipped automatic gun');
  await delay(250);
  const remaining = gun.ammo;
  await delay(250);
  assert.equal(gun.ammo, remaining, 'release stops automatic fire');
  const denied = page.evaluate(() => new Promise(resolve => {
    window.testSocket.addEventListener('message', function listen(e) {
      const msg = JSON.parse(e.data);
      if (msg.rid === 'armed-test') { window.testSocket.removeEventListener('message', listen); resolve(msg.error); }
    });
    window.testSocket.send(JSON.stringify({ type: 'prompt', prompt: 'a cube', rid: 'armed-test' }));
  }));
  assert.equal(await denied, 'Drop your gun to build');
  await delay(700);
  if (process.argv.includes('--blast')) {
    const { x, y, z } = match.seats[seat].player;
    match.explode({ x, y: y - .6, z, owner: -1 }, seat);
  } else match.damage(seat, 1000, -1);
  await page.waitForFunction(() => raxDebug().wristVideo?.frame && window.raxReplayAt);
  for (let i = 0; i < 240 && !archive && !errors.length; i++) await delay(250);
  assert.deepEqual(errors, []);
  assert.ok(archive, 'the death was exported');
  if (process.env.RAX_TRANSFER_ZIP) await writeFile(process.env.RAX_TRANSFER_ZIP, archive);
  const report = await page.evaluate(async bytes => {
    await import('./jszip.js');
    const zip = await window.JSZip.loadAsync(Uint8Array.from(atob(bytes), c => c.charCodeAt(0)));
    const demo = JSON.parse(await zip.file('rax-demo.json').async('string'));
    const { decodeReelModels } = await import('./reel-format.mjs');
    const { demoCamera } = await import('./demo-camera.mjs');
    const bank = decodeReelModels(demo, await zip.file('rax-models.bin').async('uint8array'));
    const canvas = document.createElement('canvas'), draw = demoCamera(canvas);
    const expected = document.createElement('canvas'); expected.width = 180; expected.height = 320;
    const ctx = expected.getContext('2d');
    // Rebuild every frame from the ZIP, then seek backward.
    const sequence = [...demo.frames.keys(), 15];
    for (const [order, i] of sequence.entries()) {
      draw({ ...(order ? { models: [] } : { ...bank, scenery: demo.scenery, dome: demo.dome, background: demo.sky }), ...demo.frames[i] });
      const image = await createImageBitmap(await zip.file('frame-' + String(i).padStart(5, '0') + '.png').async('blob'));
      ctx.drawImage(image, 0, 0); image.close();
      const wanted = ctx.getImageData(0, 0, 180, 320).data, got = canvas.getContext('2d').getImageData(0, 0, 180, 320).data;
      if (!got.every((c, k) => c === wanted[k])) throw Error('Decoded pixels differ on frame ' + i);
    }
    const cut = demo.cuts[0], death = cut.end - 1.5 * 60;
    const before = demo.frames.filter((_, i) => i / 30 < (death - cut.start) / 60);
    const after = demo.frames.filter((_, i) => i / 30 >= (death - cut.start) / 60 && i / 30 < demo.cuts[1].at);
    return { body: before.some(f => f.actors.some(([id]) => Object.hasOwn(demo.bodyModels, id))),
      surfaces: bank.pictures.length, skins: bank.skins.length,
      torso: new Set(after.filter(f => f.actors.some(([, x, y, z]) => Math.hypot(x-f.shot.aim.x, y-f.shot.aim.y, z-f.shot.aim.z) < 1.1))
        .map(f => JSON.stringify(f.shot.aim))).size,
      tail: after.length, aims: new Set(after.map(f => JSON.stringify(f.shot.aim))).size,
      moving: new Set(after.map(f => JSON.stringify(f.actors))).size };
  }, archive.toString('base64'));
  assert.ok(report.body && report.surfaces && report.skins && report.torso > 2 && report.tail >= 44 && report.aims > 2 && report.moving > 2, JSON.stringify(report));
  console.log('Armed input and archived death verified', report);
} finally {
  await browser.close();
  await server.close();
  await rm(dir, { recursive: true, force: true });
}
