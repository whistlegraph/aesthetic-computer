// Run with node rax/test/drone-panels-browser.mjs.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, STAGE, TOWER_DIAL } from '../world.mjs';
import { kioskPlan } from '../kiosks-plan.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-drone-panel-'));
const app = createRaxServer({ stateDir: dir, guests: false, listHandles: async () => [] });
const sockets = [];
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  async function observer(room) {
    const ws = new WebSocket(`ws://${host}/play?room=${room}&protocol=${PROTOCOL}&watch=1`);
    sockets.push(ws);
    const events = [];
    ws.on('message', (raw) => {
      const e = JSON.parse(raw);
      if (['role', 'panel', 'tower-station'].includes(e.type)) events.push(e);
    });
    await once(ws, 'open');
    return { ws, events };
  }
  const station = await observer(STAGE),
    yard = await observer('lobby');
  browser = await chromium.launch({
    args: ['--autoplay-policy=no-user-gesture-required'],
    ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}),
  });
  const page = await browser.newPage({ viewport: { width: 720, height: 480 } });
  page.setDefaultTimeout(10000);
  // Supply timestamped PCM locally so the production receiver and analyser can
  // run without an internet radio stream.
  await page.route('**/radio-stream.mjs*', route => route.fulfill({
    contentType: 'application/javascript',
    body: `export async function mixTimedMP3(audio, url, signal, emit) {
      const buffer = audio.createBuffer(1, audio.sampleRate * 8, audio.sampleRate);
      const channel = buffer.getChannelData(0);
      for (let i = 0; i < channel.length; i++) {
        const t = i / audio.sampleRate * Math.PI * 2;
        channel[i] = .4 * Math.sin(173 * t) + .18 * Math.sin(319 * t);
      }
      emit(buffer, 0, buffer.duration, Date.now() + 90);
    }`,
  }));
  const errors = [];
  page.on('pageerror', (e) => errors.push(e.message));
  await page.addInitScript(() => {
    const pad = {
      id: 'Xbox Wireless Controller',
      connected: true,
      index: 0,
      mapping: 'standard',
      axes: [0, 0, 0, 0],
      buttons: Array.from({ length: 17 }, () => ({ pressed: false, value: 0 })),
    };
    Object.defineProperty(navigator, 'getGamepads', { value: () => [pad] });
    window.button = (i, down) => {
      pad.buttons[i] = { pressed: down, value: Number(down) };
    };
  });
  const press = async (i) => {
    for (const on of [true, false])
      await page.evaluate(
        async ([i, on]) => {
          button(i, on);
          await new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(done)));
        },
        [i, on],
      );
  };
  const open = async (room, panel) => {
    await page.goto('http://' + host + '/?debug&room=' + room);
    await page.waitForFunction(
      (id) => window.raxDebug?.().seat === -1 && raxDebug().tick > 5 && raxDebug().panels.includes(id),
      panel,
    );
  };
  async function dock(face, id) {
    const yaw = (face.yaw * Math.PI) / 180;
    const pose = {
      x: face.x - Math.sin(yaw) * 2,
      y: face.y,
      z: face.z - Math.cos(yaw) * 2,
      yaw: face.yaw,
      pitch: 0,
    };
    // The first real pad input also wakes audio. Cold software-rendered
    // browser frames can span both edges of that tap. Retry while undocked.
    for (let attempt = 0; attempt < 3; attempt++) {
      await page.waitForFunction(
        ({ pose, id }) => {
          raxLook(pose);
          return raxDebug().focus === 'panel:' + id;
        },
        { pose, id },
      );
      await press(2);
      if (await page.evaluate(id => raxDebug().dock?.id === 'panel:' + id, id)) break;
    }
    await page.waitForFunction((id) => raxDebug().dock?.id === 'panel:' + id && raxDebug().dock.t === 1, id);
  }
  await open(STAGE, 'tower-dial');
  // A watching socket across the room has no dial in reach.
  station.ws.send(JSON.stringify({ type: 'look', x: -10, y: 2, z: 0, yaw: 0 }));
  station.ws.send(JSON.stringify({ type: 'tower-station', station: 'off' }));
  await dock(TOWER_DIAL, 'tower-dial');
  await page.keyboard.press('Shift');
  await page.evaluate(() => raxSfx.wake());
  await page.waitForFunction(() => raxSfx.towerWave()?.some(value => Math.abs(value) > .5));
  if (process.env.RAX_DIAL_PREVIEW) await page.screenshot({ path: process.env.RAX_DIAL_PREVIEW });
  const row = await page.evaluate(() => raxDebug().dock.hot);
  assert.equal(row.id, 'tower-dial');
  assert.equal(Math.floor(row.x), 32);
  assert.equal(Math.floor(row.y), 39);
  await press(13);
  await page.waitForFunction(() => Math.floor(raxDebug().dock?.hot?.y) === 52);
  await press(7);
  await assertEventually(() =>
    station.events.some((e) => e.type === 'tower-station' && e.towerStation === 'r8dio'),
  );
  assert.equal(app.store.data.towerStation, 'r8dio');
  assert(!station.events.some((e) => e.towerStation === 'off'));
  await press(5);
  await page.waitForFunction(() => !raxDebug().dock);
  await open('lobby', 'yard-0');
  await dock(
    kioskPlan('lobby').find((p) => p.id === 'yard-0'),
    'yard-0',
  );
  await press(0);
  await assertEventually(() => yard.events.some((e) => e.type === 'panel' && e.name === 'lift'));
  const hits = yard.events.filter((e) => e.type === 'panel');
  assert.deepEqual(
    hits.filter((e) => e.id === 'yard-0' && e.name !== 'draw').map((e) => e.name),
    ['touch', 'lift'],
  );
  assert(hits.every((e) => e.seat === -1 && e.actor === hits[0].actor && e.actor >= 0));
  await press(15);
  await page.waitForFunction(
    () => raxDebug().dock?.id && raxDebug().dock.id !== 'panel:yard-0' && raxDebug().dock.t === 1,
  );
  await press(14);
  await page.waitForFunction(() => raxDebug().dock?.id === 'panel:yard-0' && raxDebug().dock.t === 1);
  assert.deepEqual(errors, []);
  console.log(
    'An unseated drone tuned the radio, pressed a shared kiosk and cycled screens. An observing socket received the changes.',
  );
} finally {
  await browser?.close();
  for (const ws of sockets) ws.terminate();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
async function assertEventually(check) {
  for (let i = 0; i < 100; i++) {
    if (check()) return;
    await new Promise((done) => setTimeout(done, 20));
  }
  assert(check());
}
