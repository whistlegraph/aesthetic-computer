// A second player starts Obby while a real browser is looking at the rack.
// The prompt and crossed blades vanish and the browser stops sending F.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { CFG, STAGE, STAGE_HALF } from '../world.mjs';
import { HEADS_BUTTON } from '../bank-stone.mjs';
import { bowlHeight } from '../skate-bowl.mjs';
import { OBBY_BUTTON } from '../obby.mjs';
import { atRack, rackApproach } from '../raxette.mjs';

const dir = await mkdtemp(join(tmpdir(), 'bowl-stones-'));
const capture = process.env.ART_CAPTURE;
const app = createRaxServer({stateDir:dir, guests:true, movementRTC:true, listHandles:async()=>['rose'],
  verifyIdentity:async token=>({handle:token,sub:'test:'+token})});
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined, args:['--disable-webgl']});
  const page = await browser.newPage({viewport:{width:960, height:540}});
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.addInitScript(() => {
    window.acTOKEN = 'rose';
    window.RTCPeerConnection = undefined;
    window.presses = 0;
    const send = WebSocket.prototype.send;
    WebSocket.prototype.send = function (data) {
      if (typeof data === 'string' && data.includes('"type":"saber-open"')) window.presses++;
      send.call(this,data);
    };
  });
  const url = 'http://127.0.0.1:'+app.server.address().port+'/~raxette?debug&grain=0&lens=0';
  await page.goto(url);
  await page.waitForFunction(() => window.raxDebug?.().seat >= 0 && raxDebug().player);
  const m = app.rooms.get(STAGE).match;
  m.lastWash = null;
  m.now = () => Date.UTC(2026,11,13,0,1,30); // Dry court.
  await page.evaluate(() => document.querySelector('#game').setAttribute('data-inspect-hud',''));
  const hint = (enabled, game = null) => page.waitForFunction(({enabled,game}) => {
    const hud = document.querySelector('#game').raxStats?.hudRegions;
    return (raxDebug().bowlScheme ?? null) === game && hud && hud.some(r => r.id === 'saber-hint') === enabled;
  },{enabled,game});
  const snap = async name => {
    await page.waitForTimeout(500);
    if (capture) {
      await mkdir(capture, {recursive:true});
      await page.screenshot({path:join(capture, name+'.png')});
    }
  };
  await hint(true);
  const seat = await page.evaluate(() => raxDebug().seat);
  assert.ok(atRack(m.seats[seat].player));
  await snap('available');
  const other = m.join(), button = OBBY_BUTTON;
  Object.assign(m.seats[other].player, {x:button.x*.8, z:button.z*.8, y:CFG.eyeHeight,
    onGround:true, skyEntry:false, vx:0,vy:0,vz:0});
  m.flowerRetry = {number:2, until:m.tick + 1200};
  assert.ok(m.pressStone('obby', other, 0));
  await hint(false,'obby');
  await snap('during-obby');
  const busy = await page.evaluate(() => ({text:rax.describe(), state:rax.state()}));
  assert.equal(busy.state.bowlScheme,'obby');
  assert.match(busy.text,/Obby is active/);
  assert.doesNotMatch(busy.text,/Press the flower stone|Raxette saber rack|Rocket Fight panel/);
  await page.keyboard.press('KeyF');
  await page.waitForTimeout(180);
  assert.equal(await page.evaluate(() => window.presses), 0);
  assert.ok(atRack(m.seats[seat].player));
  assert.equal(m.duel.snapshot(), null);
  assert.equal(m.bowlScheme, 'obby');
  m.obby.until = m.tick + 1;
  await hint(true);
  await snap('available-again');
  assert.match(await page.evaluate(() => rax.describe()), /fight flower 2/);
  await page.keyboard.press('KeyF');
  await page.waitForFunction(() => raxDebug().bowlScheme === 'saber' && rax.state().duel?.phase === 'waiting');
  assert.equal(await page.evaluate(() => window.presses), 1);
  assert.equal(m.pressStone('obby', other, 1), false);
  await page.keyboard.press('KeyX');
  await hint(true);
  assert.equal(m.bowlTurn, 2);

  // Start and finish another round entirely between two full snapshots.
  // Even a player with no UDP must see the rack change on the backup.
  await page.waitForFunction(() => raxMovement().backup);
  const received = await page.evaluate(() => raxMovement().backupReceived);
  const [primary] = app.rooms.get(STAGE).clients.keys();
  const send = primary.send.bind(primary);
  const held = [];
  primary.send = (text,...args) => {
    if (typeof text === 'string' && text.startsWith('{"type":"snapshot"')) held.push([text,...args]);
    else send(text,...args);
  };
  try {
    assert.ok(m.pressStone('obby', other, 2));
    await hint(false,'obby');
    await page.keyboard.press('KeyF');
    assert.equal(await page.evaluate(() => window.presses), 1);
    m.obby.until = m.tick + 1;
    await hint(true);
    assert.equal(await page.evaluate(() => raxDebug().bowlTurn), 3);
    assert.ok(await page.evaluate(() => raxMovement().backupReceived) > received);
    assert.ok(held.length > 3);
    // The rocket stone must suppress the saber rack on the backup too.
    Object.assign(m.seats[other].player,{...rackApproach(other,'rocket'),
      y:CFG.eyeHeight,onGround:true,skyEntry:false,vx:0,vy:0,vz:0});
    assert.ok(m.pressStone('rocket',other,3));
    await hint(false,'rocket');
    await page.keyboard.press('KeyF');
    assert.equal(await page.evaluate(() => window.presses),1);
    m.useItem(m.seats[other],{drop:true});
    await hint(true);
    assert.equal(await page.evaluate(() => raxDebug().bowlTurn),4);
  } finally {
    primary.send = send;
    for (const args of held) send(...args);
  }
  await page.keyboard.press('KeyF');
  await page.waitForFunction(() => raxDebug().bowlScheme === 'saber' && rax.state().duel?.phase === 'waiting');
  assert.equal(await page.evaluate(() => window.presses), 2);
  assert.equal(m.duel.holders.filter(id => id != null).length, 1);
  await page.keyboard.press('KeyX');
  await hint(true);

  // Face the northeast stone and start the room's first wave from the browser.
  const p = m.seats[seat].player;
  const scale = 1 - 2.5 / Math.hypot(HEADS_BUTTON.x, HEADS_BUTTON.z);
  const x = HEADS_BUTTON.x * scale, z = HEADS_BUTTON.z * scale;
  Object.assign(p, {x,z,y:CFG.eyeHeight + bowlHeight(x,z,STAGE_HALF),
    onGround:true, skyEntry:false, sitting:false, vx:0,vy:0,vz:0,life:p.life+1});
  await page.waitForFunction(({x,z}) => Math.hypot(raxDebug().player.x-x,raxDebug().player.z-z) < .4,{x,z});
  await page.evaluate(() => raxLook({yaw:45,pitch:-5}));
  await page.waitForFunction(() => document.querySelector('#game').raxStats.hudRegions?.some(r => r.id === 'heads-hint'));
  await snap('heads-ready');
  await page.keyboard.press('KeyF');
  await page.waitForFunction(() => raxDebug().bowlScheme === 'flying-heads' && raxDebug().stageScheme === 'flying-heads');
  const countdown = m.snapshot();
  assert.ok(countdown.schemeStartTick > countdown.tick);
  assert.ok(countdown.items.some(it => it.stageSlot === 0));
  assert.match(await page.evaluate(() => rax.describe()), /Flying Heads is active/);
  await snap('heads-countdown');
  await page.waitForFunction(() => document.querySelector('#game').raxStats.hudRegions?.some(r => r.id === 'enemies-left'));
  assert.equal(m.wave,1);
  assert.ok(m.heads.some(h => !h.kind));
  await snap('heads-wave');
  for (const s of m.seats) if (s) m.damage(s.player.seat,150,-1);
  await page.waitForFunction(() => !raxDebug().bowlScheme && raxDebug().stageScheme === 'practice');
  assert.equal(m.bowlTurn,6);
  assert.deepEqual(errors, []);
  console.log('Rack restored on both sockets. Flying Heads starts, arms the team and returns to practice.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, {recursive:true, force:true});
}
