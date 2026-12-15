// The signed-in tab connects without a key. Escape takes it back.
// node rax/test/agent-lane-browser.mjs [screenshot folder]
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync, mkdirSync } from 'node:fs';
import { mkdtemp } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';

const shots = process.argv[2] || null;
if (shots) mkdirSync(shots, { recursive: true });
const dir = await mkdtemp(join(tmpdir(), 'rax-agent-lane-'));
const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => ['jeffrey'],
  verifyIdentity: async (token) => ({ handle: token, sub: `account:${token}` }) });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const port = app.server.address().port;
const browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}), headless: true, args: ['--enable-unsafe-webgpu'] });
const wait = async (test, ms = 15000, what = 'waited too long') => {
  for (const end = Date.now() + ms; Date.now() < end; await delay(50)) { const found = await test(); if (found) return found; }
  assert.fail(what);
};
let agent;
try {
  const errors = [];
  const page = await (await browser.newContext({ viewport: { width: 800, height: 500 } })).newPage();
  page.on('pageerror', (e) => errors.push(e.message));
  await page.addInitScript(() => {
    window.acTOKEN = 'jeffrey';
    localStorage.setItem('ac:fps-hud', '1');
    localStorage.setItem('rax:debug-until', String(Date.now()+180000));
  });
  await page.goto(`http://127.0.0.1:${port}/`);
  const state = () => page.evaluate(() => window.rax?.state());
  await wait(async () => { const s = await state(); return s?.connected && s.you.seated && s.you.x !== null; }, 20000, 'never seated');
  const shot = (name) => shots && page.screenshot({ path: join(shots, `${name}.png`) });

  // The agent: no Origin (ws in Node sends none), the token in its first frame.
  const heard = [];
  agent = new WebSocket(`ws://127.0.0.1:${port}/agent`);
  agent.on('message', (raw) => heard.push(JSON.parse(raw)));
  await once(agent, 'open');
  const said = (type, f = () => true) => heard.findLast((m) => m.type === type && f(m));
  await wait(() => said('lane:welcome'), 5000, 'no welcome');
  agent.send(JSON.stringify({ type: 'lane:hello', token: 'jeffrey', name: 'aesel on test' }));
  assert.deepEqual(await wait(() => said('lane:flying'), 5000, 'never flying'), { type: 'lane:flying', handle: 'jeffrey' });
  assert.equal(said('lane:asking'), undefined);
  const badge = () => page.evaluate(() => {
    const stats = document.querySelector('#game').raxStats;
    const box = stats?.hudRegions?.find(r => r.id === 'aesel');
    return box && { box, grid: stats.grid, plate: stats.hudRegions.some(r => r.id === 'agent-plate'),
      handle: stats.hudRegions.find(r => r.id === 'handle'), vitals: stats.hudRegions.find(r => r.id === 'profile-stats') };
  });
  const checkGuide = ({box, handle, vitals}) => {
    assert.ok(handle && box.x >= handle.x + handle.w, 'the donkey clears the right edge of the handle');
    if (vitals) assert.ok(vitals.x + vitals.w <= box.x, 'braincells and pulse sit left of the guide');
  };
  const linked = await wait(badge);
  checkGuide(linked);
  const { box, grid, plate } = linked;
  assert.equal(plate, false);
  assert.ok(box.x >= 0 && box.x + box.w < grid.width/2 && box.y > grid.height/2 && box.y + box.h <= grid.height);
  await shot('1-linked');

  let id = 0;
  const call = async (verb, ...args) => {
    const n = ++id;
    agent.send(JSON.stringify({ type: 'lane:do', id: n, verb, args }));
    return (await wait(() => said('lane:done', (m) => m.id === n), 40000, `${verb} never answered`)).result;
  };
  const seen = await call('state');
  assert.equal(seen.you.handle, 'jeffrey');
  assert.ok(Array.isArray(seen.nearby));
  const from = { x: seen.you.x, z: seen.you.z };
  const to = { x: from.x + 3, z: from.z };
  const walking = call('walkTo', to, { within: 1, seconds: 15 });
  if (shots) { await delay(200); await shot('2-flying'); }
  const walked = await walking;
  checkGuide(await badge());
  assert.equal(walked.ok, true, `the walk: ${JSON.stringify(walked)}`);
  const after = await call('state');
  assert.ok(Math.hypot(after.you.x - to.x, after.you.z - to.z) <= 1.6, `stood at ${after.you.x}, ${after.you.z}`);
  assert.equal((await call('look', { yaw: 90 })).ok, true);
  assert.equal((await call('say', 'hello from aesel')).ok, true);
  assert.equal((await call('eval', 'alert(1)')).ok, false);
  assert.equal(typeof (await call('describe')), 'string');

  if (shots) {
    await page.setViewportSize({ width: 360, height: 640 });
    await wait(async () => {
      const active = await badge();
      return active && active.grid.height > active.grid.width;
    });
    checkGuide(await badge());
    await shot('portrait');
  }
  // esc at the page takes the stick back, and the lane ends.
  await page.keyboard.press('Escape');
  assert.equal((await wait(() => said('lane:ended'), 5000, 'never ended')).reason, 'the tab took the stick back');
  await wait(async () => !(await badge()), 15000, 'badge stayed after release');
  await shot('3-released');
  assert.deepEqual(errors, [], 'no page errors');
  console.log(`✓ agent lane: linked silently, flown ${Math.round(Math.hypot(after.you.x - from.x, after.you.z - from.z) * 10) / 10} m, spoke, let go`);
} finally {
  try { agent?.close(); } catch {}
  await browser.close();
  await app.close();
}
