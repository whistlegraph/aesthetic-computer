// node rax/test/touch-talk-browser.mjs
// On a phone, the talk cap opens the line to say something and lets the keyboard up; what is typed is said to the room.
// ART_CAPTURE=<dir> keeps a picture of each step.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium, devices } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { JUNGLE_ROOM } from '../jungle.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-talk-'));
const app = createRaxServer({ stateDir, guests: true, listHandles: async () => ['jeffrey'], verifyIdentity: async (handle) => ({ handle, sub: 'test:' + handle }) });
const errors = [], capture = process.env.ART_CAPTURE;
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: process.env.RAX_CHROME_CHANNEL || undefined, args: ['--disable-webgl'] });
  if (capture) await mkdir(capture, { recursive: true });
  const context = await browser.newContext({ ...devices['iPhone 13 landscape'], userAgent: 'Aesthetic' });
  const page = await context.newPage();
  page.on('pageerror', (e) => errors.push(e.message));
  await page.addInitScript(() => { window.acTOKEN = 'jeffrey'; }); // (signed in: only a handle has a body)
  const snap = async (name) => { if (capture) await page.screenshot({ path: join(capture, 'talk-' + name + '.png') }); };
  const until = async (what, test, ms = 15000) => {
    for (const end = Date.now() + ms; Date.now() < end;) { if (await test()) return; await delay(50); }
    assert.fail('never: ' + what);
  };
  // (A named room: a body stands in it at once, with no fall from the sky first.)
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/~' + JUNGLE_ROOM + '?debug');
  await until('a body in the room', () => !!app.rooms.get(JUNGLE_ROOM)?.match.seats.some(Boolean));
  const cap = () => page.evaluate(() => window.raxDebug().touchButtons?.find((b) => b.name === 'talk') || null);
  await until('the talk cap', async () => !!(await cap()));
  await snap('cap');
  const b = await cap();
  await page.touchscreen.tap(b.x + b.w / 2, b.y + b.h / 2);
  await until('the line open, and the keyboard asked for', () => page.evaluate(() => {
    const names = window.raxDebug().touchButtons.map((b) => b.name);
    return names.includes('send') && document.activeElement?.tagName === 'INPUT';
  }));
  await page.keyboard.type('hi from a phone');
  await delay(300);
  await snap('typing');
  const send = (await page.evaluate(() => window.raxDebug().touchButtons)).find((b) => b.name === 'send');
  await page.touchscreen.tap(send.x + send.w / 2, send.y + send.h / 2);
  await until('said to the room, and heard back', () => page.evaluate(() => window.rax.state().said.some((c) => c.text === 'hi from a phone')));
  await until('the talk cap back', async () => !!(await cap()));
  assert.deepEqual(errors, []);
  console.log('ok: talk cap → keyboard → said');
} finally {
  await browser?.close();
  await app.close?.();
  app.server.close();
  await rm(stateDir, { recursive: true, force: true });
}
